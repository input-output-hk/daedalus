//! Detects a cardano-node that has no established peers while the machine can
//! reach the network.
//!
//! Two signals start the test: the node's own Prometheus metric
//! `peerSelection.EstablishedPeers` staying at zero, and the line the node
//! writes when its peer governor gives up (`BootstrapPeersCriticalTimeoutError`).
//! Both lead to the same reachability test before anything is restarted: a
//! machine that cannot reach a bootstrap relay is offline, and a restart would
//! not help it.
//!
//! Metrics are trusted only when they come from the node the watchdog started.
//! A port taken by another process, or by an older node, answers with another
//! start time; that and every other failure to read the count is `Unknown`,
//! which is never taken for zero peers.

use std::net::{IpAddr, SocketAddr};
use std::sync::Arc;
use std::time::{Duration, Instant, SystemTime};

use tokio::net::TcpStream;
use tokio::sync::watch;
use tokio::task::JoinSet;
use tokio::time::{MissedTickBehavior, interval_at, sleep_until, timeout};
use tracing::{info, warn};

use super::probe::HttpProbe;
use crate::topology::{self, Relay};

/// The node's established peer count as exposed with the shipped
/// `PrometheusSimple suffix` backend and the `cardano.node.metrics.` prefix.
pub const ESTABLISHED_PEERS: &str = "cardano_node_metrics_peerSelection_EstablishedPeers_int";
/// Unix seconds at which the node started.
pub const START_TIME: &str = "cardano_node_metrics_node_start_time_int";
/// How far the node's start time may differ from the watchdog's spawn time.
pub const START_TIME_WINDOW_SECS: u64 = 60;
/// The route of the node's metrics server.
pub const METRICS_PATH: &str = "/metrics";
/// Largest metrics body read.
const MAX_METRICS_BYTES: usize = 4 * 1024 * 1024;
/// Intervals between two readings that the timer makes while the machine is
/// awake. A longer gap means the machine slept.
const TICKS_BEFORE_SLEEP: u32 = 3;
/// Largest number of doublings of the required duration.
const MAX_DOUBLINGS: u32 = 16;
/// The text the node writes when its peer governor fails for good.
pub const CRITICAL_TIMEOUT_ERROR: &str = "BootstrapPeersCriticalTimeoutError";
const CRITICAL_FAILURE_TRACE: &str = "OutboundGovernorCriticalFailure";

/// True for the line of node output that reports the governor's critical
/// failure with the bootstrap timeout, in the human-readable and the JSON
/// formats (`... TraceOutboundGovernorCriticalFailure
/// BootstrapPeersCriticalTimeoutError`, `"reason":"BootstrapPeersCriticalTimeoutError"`).
pub fn is_critical_timeout_line(line: &str) -> bool {
    line.contains(CRITICAL_TIMEOUT_ERROR) && line.contains(CRITICAL_FAILURE_TRACE)
}

/// The values read from one metrics body.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct Metrics {
    pub established: Option<u64>,
    pub start_time: Option<u64>,
}

fn parse_value(text: &str) -> Option<u64> {
    text.parse::<u64>().ok().or_else(|| {
        let f = text.parse::<f64>().ok()?;
        (f.is_finite() && f >= 0.0 && f.fract() == 0.0 && f < u64::MAX as f64).then_some(f as u64)
    })
}

/// Reads the two metrics from a Prometheus text body. Comment lines and every
/// other metric are skipped.
pub fn parse_metrics(body: &str) -> Metrics {
    let mut m = Metrics::default();
    for line in body.lines() {
        if line.starts_with('#') {
            continue;
        }
        let mut parts = line.split_whitespace();
        let (Some(name), Some(value)) = (parts.next(), parts.next()) else {
            continue;
        };
        match name {
            ESTABLISHED_PEERS => m.established = parse_value(value),
            START_TIME => m.start_time = parse_value(value),
            _ => {}
        }
    }
    m
}

/// What one reading of the node's metrics says.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Reading {
    /// The node the watchdog started reports this many established peers.
    Peers(u64),
    /// No usable answer from our node; the string says why.
    Unknown(String),
}

/// Judges `metrics` for the node started at `spawned_unix_secs`.
pub fn judge(metrics: &Metrics, spawned_unix_secs: u64) -> Reading {
    let Some(start) = metrics.start_time else {
        return Reading::Unknown("the reply has no node start time".to_string());
    };
    if start.abs_diff(spawned_unix_secs) > START_TIME_WINDOW_SECS {
        return Reading::Unknown(format!(
            "the reply is from another process: start time {start}, this node started at {spawned_unix_secs}"
        ));
    }
    match metrics.established {
        Some(n) => Reading::Peers(n),
        None => Reading::Unknown("the reply has no established peer count".to_string()),
    }
}

/// Where the node's metrics are read from.
pub struct MetricsSource {
    probe: HttpProbe,
    spawned_unix_secs: u64,
}

impl MetricsSource {
    pub fn new(port: u16, timeout: Duration, spawned_unix_secs: u64) -> Self {
        Self {
            probe: HttpProbe::new(
                SocketAddr::from(([127, 0, 0, 1], port)),
                METRICS_PATH,
                timeout,
                None,
            ),
            spawned_unix_secs,
        }
    }

    pub async fn read(&self) -> Reading {
        match self.probe.fetch(MAX_METRICS_BYTES).await {
            Ok(reply) if reply.status == 200 => {
                let body = String::from_utf8_lossy(&reply.body);
                judge(&parse_metrics(&body), self.spawned_unix_secs)
            }
            Ok(reply) => Reading::Unknown(format!("status {}", reply.status)),
            Err(outcome) => Reading::Unknown(
                outcome
                    .describe(self.probe.timeout())
                    .unwrap_or_else(|| format!("{outcome:?}")),
            ),
        }
    }
}

#[derive(Debug, Clone)]
pub struct TimerSettings {
    pub interval: Duration,
    pub timeout: Duration,
    /// How long the count must stay at zero, already scaled for the restarts
    /// so far.
    pub required: Duration,
    /// How long after a failed reachability test the next one waits.
    pub recheck: Duration,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Step {
    Wait,
    /// The count has been zero for `zero_for`: run the reachability test.
    Test {
        zero_for: Duration,
    },
}

/// Turns readings into the moment to test reachability. A plain state
/// machine: it holds no clock, so its tests drive it with synthetic time.
pub struct PeerTimer {
    settings: TimerSettings,
    zero_since: Option<Instant>,
    retest_at: Option<Instant>,
    last_tick: (Instant, SystemTime),
}

impl PeerTimer {
    /// A timer counting from `now`, which is when the node became ready.
    pub fn new(settings: TimerSettings, now: Instant, wall: SystemTime) -> Self {
        Self {
            settings,
            zero_since: None,
            retest_at: None,
            last_tick: (now, wall),
        }
    }

    fn max_gap(&self) -> Duration {
        self.settings.interval * TICKS_BEFORE_SLEEP + self.settings.timeout
    }

    /// Takes one reading made at `now` on the monotonic clock and `wall` on
    /// the wall clock. A gap since the last reading longer than a running
    /// timer makes, by either clock, is a sleep: the count starts again from
    /// this reading.
    pub fn on_reading(&mut self, reading: &Reading, now: Instant, wall: SystemTime) -> Step {
        let (last, last_wall) = std::mem::replace(&mut self.last_tick, (now, wall));
        let gap = now
            .saturating_duration_since(last)
            .max(wall.duration_since(last_wall).unwrap_or(Duration::MAX));
        if gap > self.max_gap() {
            self.zero_since = None;
            self.retest_at = None;
        }
        match reading {
            Reading::Peers(0) => {}
            Reading::Peers(_) | Reading::Unknown(_) => {
                self.zero_since = None;
                self.retest_at = None;
                return Step::Wait;
            }
        }
        let since = *self.zero_since.get_or_insert(now);
        let zero_for = now.saturating_duration_since(since);
        if zero_for < self.settings.required || self.retest_at.is_some_and(|at| now < at) {
            return Step::Wait;
        }
        Step::Test { zero_for }
    }

    /// The reachability test found no relay: the next one waits.
    pub fn test_failed(&mut self, now: Instant) {
        self.retest_at = Some(now + self.settings.recheck);
    }
}

/// How the node came to be judged stuck.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Trigger {
    Metrics,
    Log,
}

impl Trigger {
    pub fn as_str(self) -> &'static str {
        match self {
            Trigger::Metrics => "metrics",
            Trigger::Log => "log",
        }
    }
}

/// The verdict: the node has no peers and a relay is reachable.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NoPeers {
    pub trigger: Trigger,
    /// How long the count had been zero; 0 for the log trigger.
    pub no_peers_ms: u64,
    /// The relay the reachability test connected to.
    pub reachable_relay: String,
}

/// The reachability test: resolve each relay name afresh and open a TCP
/// connection to the resulting addresses. Returns the first relay that
/// accepts, as `host (address:port)`; the error says why none did.
pub async fn reachable_relay<F, Fut>(
    relays: &[Relay],
    resolve_limit: Duration,
    connect_limit: Duration,
    lookup: F,
) -> Result<String, String>
where
    F: Fn(String) -> Fut,
    Fut: std::future::Future<Output = std::io::Result<Vec<IpAddr>>> + Send + 'static,
{
    if relays.is_empty() {
        return Err("the topology lists no relay to test".to_string());
    }
    let names = relays
        .iter()
        .filter(|r| r.host.parse::<IpAddr>().is_err())
        .map(|r| r.host.clone())
        .collect();
    let lookups = topology::resolve_names(&names, resolve_limit, lookup).await;
    let mut candidates: Vec<(String, SocketAddr)> = Vec::new();
    let mut unresolved: Vec<String> = Vec::new();
    for relay in relays {
        if let Ok(ip) = relay.host.parse::<IpAddr>() {
            if ip.is_unspecified() {
                continue;
            }
            candidates.push((relay.host.clone(), SocketAddr::new(ip, relay.port)));
            continue;
        }
        match lookups.get(&relay.host).map(|l| &l.result) {
            Some(Ok(addresses)) => {
                for ip in addresses {
                    candidates.push((relay.host.clone(), SocketAddr::new(*ip, relay.port)));
                }
            }
            Some(Err(why)) => unresolved.push(format!("{}: {why}", relay.host)),
            None => unresolved.push(format!("{}: no result", relay.host)),
        }
    }
    if candidates.is_empty() {
        return Err(format!(
            "no relay name resolved ({})",
            unresolved.join("; ")
        ));
    }
    let mut tasks = JoinSet::new();
    let tried = candidates.len();
    for (host, addr) in candidates {
        tasks.spawn(async move {
            match timeout(connect_limit, TcpStream::connect(addr)).await {
                Ok(Ok(_)) => Ok(format!("{host} ({addr})")),
                Ok(Err(e)) => Err(format!("{addr}: {e}")),
                Err(_) => Err(format!(
                    "{addr}: no answer within {} ms",
                    connect_limit.as_millis()
                )),
            }
        });
    }
    let mut failures = Vec::new();
    while let Some(joined) = tasks.join_next().await {
        match joined {
            Ok(Ok(relay)) => return Ok(relay),
            Ok(Err(why)) => failures.push(why),
            Err(_) => {}
        }
    }
    Err(format!(
        "none of {tried} relay addresses accepted a connection ({})",
        failures.join("; ")
    ))
}

/// The kinds of reason metrics were unusable during the current stretch, so
/// each kind is logged once. A kind is the reason up to its first colon, which
/// leaves out details such as start times that change from reading to reading.
#[derive(Default)]
struct UnknownReasons(Vec<String>);

impl UnknownReasons {
    /// True when no reason of this kind was seen since the metrics were last usable.
    fn first_time(&mut self, why: &str) -> bool {
        let kind = why.split_once(':').map_or(why, |(kind, _)| kind);
        if self.0.iter().any(|k| k == kind) {
            return false;
        }
        self.0.push(kind.to_string());
        true
    }

    /// Forgets the stretch; true when it had logged any reason.
    fn clear(&mut self) -> bool {
        let had = !self.0.is_empty();
        self.0.clear();
        had
    }
}

/// Reads the node's metrics on an interval, listens for the critical failure
/// line, and sends one verdict when the node is stuck and a relay is
/// reachable. `source` is None when no metrics port is configured: only the
/// log signal is then used. `test` is the reachability test.
pub async fn run<T, TFut>(
    timer_settings: TimerSettings,
    source: Option<MetricsSource>,
    mut log_hit: watch::Receiver<bool>,
    test: T,
    verdict: watch::Sender<Option<NoPeers>>,
) where
    T: Fn() -> TFut,
    TFut: std::future::Future<Output = Result<String, String>>,
{
    let mut timer = PeerTimer::new(timer_settings.clone(), Instant::now(), SystemTime::now());
    let mut tick = interval_at(
        tokio::time::Instant::now() + timer_settings.interval,
        timer_settings.interval,
    );
    tick.set_missed_tick_behavior(MissedTickBehavior::Delay);
    let mut unknown_reasons = UnknownReasons::default();
    let mut log_test_at: Option<tokio::time::Instant> = None;
    let mut log_open = true;
    loop {
        let retest = async {
            match log_test_at {
                Some(at) => sleep_until(at).await,
                None => std::future::pending().await,
            }
        };
        tokio::select! {
            _ = tick.tick(), if source.is_some() => {
                let Some(source) = source.as_ref() else { continue };
                let reading = source.read().await;
                if let Reading::Unknown(why) = &reading {
                    if unknown_reasons.first_time(why) {
                        warn!("node peer watch: metrics not usable, not acting on them: {why}");
                    }
                } else if unknown_reasons.clear() {
                    info!("node peer watch: metrics read again");
                }
                if let Step::Test { zero_for } = timer.on_reading(&reading, Instant::now(), SystemTime::now()) {
                    info!(
                        "node peer watch: no established peers for {} s; testing whether a bootstrap relay is reachable",
                        zero_for.as_secs()
                    );
                    match test().await {
                        Ok(relay) => {
                            let _ = verdict.send(Some(NoPeers {
                                trigger: Trigger::Metrics,
                                no_peers_ms: zero_for.as_millis() as u64,
                                reachable_relay: relay,
                            }));
                            return;
                        }
                        Err(why) => {
                            warn!(
                                "node peer watch: no established peers, but no bootstrap relay is reachable ({why}); not restarting, testing again in {} s",
                                timer_settings.recheck.as_secs()
                            );
                            timer.test_failed(Instant::now());
                        }
                    }
                }
            }
            changed = log_hit.changed(), if log_open => {
                match changed {
                    Err(_) => log_open = false,
                    Ok(()) => {
                        if *log_hit.borrow_and_update() && log_test_at.is_none() {
                            info!("node peer watch: the node reported {CRITICAL_TIMEOUT_ERROR}");
                            log_test_at = Some(tokio::time::Instant::now());
                        }
                    }
                }
            }
            _ = retest => {
                match test().await {
                    Ok(relay) => {
                        let _ = verdict.send(Some(NoPeers {
                            trigger: Trigger::Log,
                            no_peers_ms: 0,
                            reachable_relay: relay,
                        }));
                        return;
                    }
                    Err(why) => {
                        warn!(
                            "node peer watch: the node reported {CRITICAL_TIMEOUT_ERROR}, but no bootstrap relay is reachable ({why}); not restarting, testing again in {} s",
                            timer_settings.recheck.as_secs()
                        );
                        log_test_at = Some(tokio::time::Instant::now() + timer_settings.recheck);
                    }
                }
            }
        }
    }
}

/// The required duration for the next verdict: `base` doubled once for each
/// restart already in the window.
pub fn scaled_required(base: Duration, restarts_in_window: u32) -> Duration {
    base.saturating_mul(1u32 << restarts_in_window.min(MAX_DOUBLINGS))
}

/// A shared sender for the log signal, set by the readers of node output.
pub type LogSignal = Arc<watch::Sender<bool>>;

/// Marks the log signal. Called from the thread that reads node output.
pub fn raise(signal: &LogSignal) {
    signal.send_replace(true);
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicU64, Ordering};
    use tokio::io::{AsyncReadExt, AsyncWriteExt};
    use tokio::net::TcpListener;

    /// A captured body: comments, other metrics, and the two read.
    const BODY: &str = "# TYPE cardano_node_metrics_peerSelection_KnownPeers_int gauge\n\
cardano_node_metrics_peerSelection_KnownPeers_int 18\n\
# TYPE cardano_node_metrics_peerSelection_EstablishedPeers_int gauge\n\
cardano_node_metrics_peerSelection_EstablishedPeers_int 7\n\
cardano_node_metrics_peerSelection_EstablishedBigLedgerPeers_int 5\n\
# TYPE cardano_node_metrics_node_start_time_int gauge\n\
cardano_node_metrics_node_start_time_int 1793000000\n\
# EOF\n";

    #[test]
    fn parse_metrics_reads_the_two_values_by_exact_name() {
        let m = parse_metrics(BODY);
        assert_eq!(m.established, Some(7));
        assert_eq!(m.start_time, Some(1_793_000_000));
    }

    #[test]
    fn parse_metrics_ignores_other_names_and_junk() {
        let m = parse_metrics(
            "EstablishedPeers 3\nx\n\ncardano_node_metrics_peerSelection_EstablishedPeers_int abc\n",
        );
        assert_eq!(m, Metrics::default());
        let m = parse_metrics("cardano_node_metrics_peerSelection_EstablishedPeers_int 4.0\n");
        assert_eq!(m.established, Some(4));
    }

    #[test]
    fn judge_accepts_our_node_and_refuses_foreign_or_missing_data() {
        let m = parse_metrics(BODY);
        assert_eq!(judge(&m, 1_793_000_005), Reading::Peers(7));
        assert!(
            matches!(judge(&m, 1_793_000_061), Reading::Unknown(why) if why.contains("another process"))
        );
        assert!(matches!(judge(&m, 1_793_000_060), Reading::Peers(7)));
        let no_start = Metrics {
            established: Some(0),
            start_time: None,
        };
        assert!(matches!(judge(&no_start, 1), Reading::Unknown(_)));
        let no_peers = Metrics {
            established: None,
            start_time: Some(1),
        };
        assert!(matches!(judge(&no_peers, 1), Reading::Unknown(_)));
    }

    #[test]
    fn critical_timeout_line_matches_the_node_trace_in_both_formats() {
        assert!(is_critical_timeout_line(
            "[daedalus:cardano.node.Net.PeerSelection.Selection.OutboundGovernorCriticalFailure:Error:60] [2026-10-28 10:20:49.31 UTC] TraceOutboundGovernorCriticalFailure BootstrapPeersCriticalTimeoutError"
        ));
        assert!(is_critical_timeout_line(
            r#"{"data":{"kind":"OutboundGovernorCriticalFailure","reason":"BootstrapPeersCriticalTimeoutError"},"ns":"Net.PeerSelection.Selection.OutboundGovernorCriticalFailure"}"#
        ));
        assert!(!is_critical_timeout_line(
            "BootstrapPeersCriticalTimeoutError"
        ));
        assert!(!is_critical_timeout_line(
            "TraceOutboundGovernorCriticalFailure SomeOtherException"
        ));
    }

    fn timer_settings() -> TimerSettings {
        TimerSettings {
            interval: Duration::from_secs(60),
            timeout: Duration::from_secs(5),
            required: Duration::from_secs(1200),
            recheck: Duration::from_secs(300),
        }
    }

    struct Rig {
        t: PeerTimer,
        now: Instant,
        wall: SystemTime,
    }

    impl Rig {
        fn new() -> Self {
            let now = Instant::now();
            let wall = SystemTime::now();
            Rig {
                t: PeerTimer::new(timer_settings(), now, wall),
                now,
                wall,
            }
        }

        fn after(&mut self, secs: u64, reading: Reading) -> Step {
            self.now += Duration::from_secs(secs);
            self.wall += Duration::from_secs(secs);
            self.t.on_reading(&reading, self.now, self.wall)
        }

        /// Readings every minute for `minutes`, returning the first Test.
        fn minutes(&mut self, minutes: u64, reading: Reading) -> Option<Step> {
            (0..minutes)
                .map(|_| self.after(60, reading.clone()))
                .find(|s| *s != Step::Wait)
        }
    }

    #[test]
    fn timer_tests_after_twenty_minutes_of_zero() {
        let mut r = Rig::new();
        assert!(r.minutes(20, Reading::Peers(0)).is_none());
        assert_eq!(
            r.after(60, Reading::Peers(0)),
            Step::Test {
                zero_for: Duration::from_secs(1200)
            }
        );
    }

    #[test]
    fn a_peer_or_an_unknown_reading_resets_the_count() {
        let mut r = Rig::new();
        assert!(r.minutes(15, Reading::Peers(0)).is_none());
        r.after(60, Reading::Peers(2));
        assert!(r.minutes(15, Reading::Peers(0)).is_none());
        r.after(60, Reading::Unknown("x".into()));
        assert!(r.minutes(15, Reading::Peers(0)).is_none());
        assert!(r.minutes(10, Reading::Peers(0)).is_some());
    }

    #[test]
    fn a_wake_restarts_the_count_from_the_wake() {
        let mut r = Rig::new();
        assert!(r.minutes(18, Reading::Peers(0)).is_none());
        // The machine slept for three hours.
        assert_eq!(r.after(3 * 3600, Reading::Peers(0)), Step::Wait);
        assert!(r.minutes(19, Reading::Peers(0)).is_none());
        assert!(r.minutes(2, Reading::Peers(0)).is_some());
    }

    #[test]
    fn a_failed_test_waits_the_recheck_interval() {
        let mut r = Rig::new();
        assert!(r.minutes(21, Reading::Peers(0)).is_some());
        r.t.test_failed(r.now);
        assert!(r.minutes(4, Reading::Peers(0)).is_none());
        assert!(r.minutes(2, Reading::Peers(0)).is_some());
    }

    #[test]
    fn required_duration_doubles_per_restart_in_the_window() {
        let base = Duration::from_secs(1200);
        assert_eq!(scaled_required(base, 0), base);
        assert_eq!(scaled_required(base, 1), base * 2);
        assert_eq!(scaled_required(base, 2), base * 4);
    }

    #[test]
    fn each_kind_of_unknown_reason_is_logged_once_per_stretch() {
        let mut r = UnknownReasons::default();
        assert!(r.first_time("connect: connection refused"));
        assert!(!r.first_time("connect: connection refused"));
        assert!(r.first_time(
            "the reply is from another process: start time 1000, this node started at 5"
        ));
        assert!(!r.first_time(
            "the reply is from another process: start time 1001, this node started at 5"
        ));
        assert!(!r.first_time("connect: connection refused"));
        assert!(r.clear());
        assert!(!r.clear());
        assert!(r.first_time("connect: connection refused"));
    }

    async fn listener() -> (TcpListener, u16) {
        let l = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        (l, port)
    }

    fn stub(
        ip: &'static str,
    ) -> impl Fn(String) -> std::future::Ready<std::io::Result<Vec<IpAddr>>> {
        move |_| std::future::ready(Ok(vec![ip.parse().unwrap()]))
    }

    #[tokio::test]
    async fn reachable_relay_connects_to_a_resolved_address() {
        let (_l, port) = listener().await;
        let relays = vec![Relay {
            host: "relay.example".into(),
            port,
        }];
        let found = reachable_relay(
            &relays,
            Duration::from_secs(1),
            Duration::from_secs(1),
            stub("127.0.0.1"),
        )
        .await
        .unwrap();
        assert!(found.starts_with("relay.example (127.0.0.1:"));
    }

    #[tokio::test]
    async fn reachable_relay_fails_when_nothing_accepts_or_nothing_resolves() {
        let (l, port) = listener().await;
        drop(l);
        let relays = vec![Relay {
            host: "relay.example".into(),
            port,
        }];
        let err = reachable_relay(
            &relays,
            Duration::from_secs(1),
            Duration::from_secs(1),
            stub("127.0.0.1"),
        )
        .await
        .unwrap_err();
        assert!(err.contains("none of 1 relay addresses"), "{err}");
        let err = reachable_relay(
            &relays,
            Duration::from_secs(1),
            Duration::from_secs(1),
            |_| std::future::ready(Err(std::io::Error::other("dns down"))),
        )
        .await
        .unwrap_err();
        assert!(err.contains("no relay name resolved"), "{err}");
        assert!(
            reachable_relay(
                &[],
                Duration::from_secs(1),
                Duration::from_secs(1),
                stub("127.0.0.1")
            )
            .await
            .is_err()
        );
    }

    #[tokio::test]
    async fn reachable_relay_connects_to_an_ip_literal_without_resolving() {
        let (_l, port) = listener().await;
        let relays = vec![Relay {
            host: "127.0.0.1".into(),
            port,
        }];
        let found = reachable_relay(
            &relays,
            Duration::from_secs(1),
            Duration::from_secs(1),
            |_| std::future::ready(Err(std::io::Error::other("must not be called"))),
        )
        .await;
        assert!(found.is_ok());
    }

    /// A metrics server whose count and start time come from atomics. It reads
    /// each request before replying: a socket closed with unread data sends a
    /// reset, and Windows discards a reply the client has not yet read when the
    /// reset arrives.
    async fn serve_metrics(peers: Arc<AtomicU64>, start: u64) -> u16 {
        let (l, port) = listener().await;
        tokio::spawn(async move {
            while let Ok((mut s, _)) = l.accept().await {
                let mut request = Vec::new();
                let mut chunk = [0u8; 1024];
                while !request.windows(4).any(|w| w == b"\r\n\r\n") {
                    match s.read(&mut chunk).await {
                        Ok(0) | Err(_) => break,
                        Ok(n) => request.extend_from_slice(&chunk[..n]),
                    }
                }
                let body = format!(
                    "{ESTABLISHED_PEERS} {}\n{START_TIME} {start}\n",
                    peers.load(Ordering::Relaxed)
                );
                let _ = s
                    .write_all(
                        format!(
                            "HTTP/1.1 200 OK\r\nContent-Length: {}\r\n\r\n{body}",
                            body.len()
                        )
                        .as_bytes(),
                    )
                    .await;
            }
        });
        port
    }

    fn fast() -> TimerSettings {
        TimerSettings {
            interval: Duration::from_millis(20),
            timeout: Duration::from_millis(200),
            required: Duration::from_millis(150),
            recheck: Duration::from_millis(100),
        }
    }

    /// Seconds since the Unix epoch.
    fn unix_secs() -> u64 {
        SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap_or_default()
            .as_secs()
    }

    #[tokio::test]
    async fn run_reports_zero_peers_once_a_relay_is_reachable() {
        let peers = Arc::new(AtomicU64::new(0));
        let start = unix_secs();
        let port = serve_metrics(peers, start).await;
        let (_log_tx, log_rx) = watch::channel(false);
        let (tx, mut rx) = watch::channel(None);
        let source = MetricsSource::new(port, Duration::from_millis(200), start);
        tokio::spawn(run(
            fast(),
            Some(source),
            log_rx,
            || async { Ok("relay".to_string()) },
            tx,
        ));
        timeout(Duration::from_secs(5), rx.changed())
            .await
            .unwrap()
            .unwrap();
        let v = rx.borrow().clone().unwrap();
        assert_eq!(v.trigger, Trigger::Metrics);
        assert!(v.no_peers_ms >= 150);
    }

    #[tokio::test]
    async fn run_does_not_report_while_the_relay_is_unreachable_and_reports_once_it_is() {
        let peers = Arc::new(AtomicU64::new(0));
        let start = unix_secs();
        let port = serve_metrics(peers, start).await;
        let (_log_tx, log_rx) = watch::channel(false);
        let (tx, mut rx) = watch::channel(None);
        let source = MetricsSource::new(port, Duration::from_millis(200), start);
        let online = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let tests = Arc::new(AtomicU64::new(0));
        let (o, t) = (Arc::clone(&online), Arc::clone(&tests));
        tokio::spawn(run(
            fast(),
            Some(source),
            log_rx,
            move || {
                let (o, t) = (Arc::clone(&o), Arc::clone(&t));
                async move {
                    t.fetch_add(1, Ordering::Relaxed);
                    if o.load(Ordering::Relaxed) {
                        Ok("relay".to_string())
                    } else {
                        Err("offline".to_string())
                    }
                }
            },
            tx,
        ));
        timeout(Duration::from_secs(5), async {
            while tests.load(Ordering::Relaxed) < 2 {
                tokio::time::sleep(Duration::from_millis(10)).await;
            }
        })
        .await
        .unwrap();
        assert!(rx.borrow().is_none());
        online.store(true, Ordering::Relaxed);
        timeout(Duration::from_secs(5), rx.changed())
            .await
            .unwrap()
            .unwrap();
        assert!(rx.borrow().is_some());
    }

    #[tokio::test]
    async fn run_ignores_metrics_from_another_process() {
        let peers = Arc::new(AtomicU64::new(0));
        let port = serve_metrics(peers, 1_000).await;
        let (_log_tx, log_rx) = watch::channel(false);
        let (tx, rx) = watch::channel(None);
        let source = MetricsSource::new(port, Duration::from_millis(200), unix_secs());
        tokio::spawn(run(
            fast(),
            Some(source),
            log_rx,
            || async { Ok("relay".to_string()) },
            tx,
        ));
        tokio::time::sleep(Duration::from_millis(500)).await;
        assert!(rx.borrow().is_none());
    }

    #[tokio::test]
    async fn run_acts_on_the_log_signal_without_metrics() {
        let (log_tx, log_rx) = watch::channel(false);
        let (tx, mut rx) = watch::channel(None);
        tokio::spawn(run(
            fast(),
            None,
            log_rx,
            || async { Ok("relay".to_string()) },
            tx,
        ));
        let log_tx = Arc::new(log_tx);
        raise(&log_tx);
        timeout(Duration::from_secs(5), rx.changed())
            .await
            .unwrap()
            .unwrap();
        assert_eq!(rx.borrow().clone().unwrap().trigger, Trigger::Log);
        drop(log_tx);
    }

    #[test]
    fn the_restart_cap_is_a_sliding_window() {
        use crate::health::budget::RestartBudget;
        let h = Duration::from_secs(3600);
        let mut b = RestartBudget::new(2, 6 * h);
        let t = Instant::now();
        assert!(b.record(t).will_restart);
        assert!(b.record(t + 5 * h).will_restart);
        // Both earlier restarts lie within the six hours before this one.
        assert!(!b.record(t + 5 * h + h / 2).will_restart);
        let mut b = RestartBudget::new(2, 6 * h);
        assert!(b.record(t).will_restart);
        assert!(b.record(t + 5 * h).will_restart);
        // The first has left the window by now.
        assert!(b.record(t + 6 * h + h / 60).will_restart);
    }
}
