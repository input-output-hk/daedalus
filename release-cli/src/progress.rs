//! Complete-message output for concurrent release workers. Standalone commands
//! keep stderr diagnostics, including binary-only Windows signing streams.
use anyhow::{Context, Result, ensure};
use std::{
    cell::Cell,
    fmt,
    io::{self, BufRead, BufReader, Write},
    process::{Child, Command, Output, Stdio},
    sync::{
        Mutex,
        mpsc::{self, SyncSender},
    },
    thread::{self, JoinHandle},
};

static OUTPUT: Mutex<Option<SyncSender<String>>> = Mutex::new(None);
thread_local! { static WORKER: Cell<Option<&'static str>> = const { Cell::new(None) }; }

#[macro_export]
macro_rules! progress {
    ($($args:tt)*) => { $crate::progress::message(format_args!($($args)*)) };
}

pub fn message(args: fmt::Arguments<'_>) {
    report(WORKER.get(), &args.to_string());
}

fn report(worker: Option<&str>, text: &str) {
    let sender = OUTPUT.lock().unwrap().clone();
    if let Some(sender) = sender {
        let message = match worker {
            Some(worker) => format!("[{worker}] {text}"),
            None => text.to_owned(),
        };
        // The output thread reports a broken pipe when the session is drained.
        let _ = sender.send(message);
    } else {
        eprintln!("{text}");
    }
}

pub struct Session {
    output: Option<JoinHandle<io::Result<()>>>,
}

impl Session {
    pub fn start() -> Result<Self> {
        let mut active = OUTPUT.lock().unwrap();
        ensure!(active.is_none(), "another progress coordinator is active");
        let (sender, messages) = mpsc::sync_channel::<String>(256);
        let output = thread::Builder::new()
            .name("release-progress".into())
            .spawn(move || {
                for message in messages {
                    let mut stdout = io::stdout().lock();
                    writeln!(stdout, "{message}")?;
                    stdout.flush()?;
                }
                Ok(())
            })?;
        *active = Some(sender);
        Ok(Self {
            output: Some(output),
        })
    }

    pub fn finish(mut self) -> Result<()> {
        self.drain()
    }

    fn drain(&mut self) -> Result<()> {
        if let Some(output) = self.output.take() {
            OUTPUT.lock().unwrap().take();
            output
                .join()
                .map_err(|_| anyhow::anyhow!("progress output thread panicked"))??;
        }
        Ok(())
    }
}

impl Drop for Session {
    fn drop(&mut self) {
        let _ = self.drain();
    }
}

pub fn in_worker<T>(name: &'static str, work: impl FnOnce() -> T) -> T {
    WORKER.set(Some(name));
    work()
}

/// Drain diagnostics concurrently with stdout; never inherit a worker's stderr.
pub fn capture_stderr(child: &mut Child, verbose: bool) -> Result<JoinHandle<io::Result<Vec<u8>>>> {
    let stderr = child.stderr.take().context("missing subprocess stderr")?;
    let worker = WORKER.get();
    Ok(thread::spawn(move || {
        let mut captured = Vec::new();
        let mut reader = BufReader::new(stderr);
        let mut line = Vec::new();
        while reader.read_until(b'\n', &mut line)? != 0 {
            captured.extend_from_slice(&line);
            if verbose {
                report(worker, String::from_utf8_lossy(&line).trim_end());
            }
            line.clear();
        }
        Ok(captured)
    }))
}

pub fn stderr_result(reader: JoinHandle<io::Result<Vec<u8>>>) -> Result<Vec<u8>> {
    Ok(reader
        .join()
        .map_err(|_| anyhow::anyhow!("subprocess diagnostic reader panicked"))??)
}

pub fn command_output(command: &mut Command, verbose: bool) -> Result<Output> {
    let mut child = command
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()?;
    let diagnostics = capture_stderr(&mut child, verbose)?;
    let result = child.wait_with_output();
    let stderr = stderr_result(diagnostics)?;
    let mut output = result?;
    output.stderr = stderr;
    Ok(output)
}

/// tracing formats an event through multiple writes. Buffer until the event's
/// writer is dropped, so another worker cannot split it apart.
#[derive(Default)]
pub struct TraceWriter(Vec<u8>);
impl Write for TraceWriter {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.0.extend_from_slice(bytes);
        Ok(bytes.len())
    }
    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}
impl Drop for TraceWriter {
    fn drop(&mut self) {
        if !self.0.is_empty() {
            report(WORKER.get(), String::from_utf8_lossy(&self.0).trim_end());
        }
    }
}
