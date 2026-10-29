// Test helper: mock mithril-client.
//
// Handles two subcommands that the watchdog uses:
//
//   cardano-db snapshot show latest
//     → prints snapshot metadata JSON to stdout and exits 0.
//
//   cardano-db download latest --download-dir <dir> [--include-ancillary]
//       [--start <n> --end <m>]
//     → emits JSON progress lines, creates a valid staged-DB layout under
//       <dir>, and exits 0.  With --start/--end it also writes the immutable
//       trio for every number in the range, containing "certified <n>", and
//       with --include-ancillary the trio for <m> + 1, containing "ancillary".
//
// MOCK_MITHRIL_ARGS_FILE, if set, receives the download arguments as a JSON
// array so tests can assert what the watchdog passed.
//
// With MOCK_MITHRIL_SHOW_FILE=<path>, "snapshot show" creates that file before
// it answers, so a test can tell that the watchdog's probe has started.
//
// "snapshot show" states a database size of 1000 bytes, or of
// MOCK_SNAPSHOT_SIZE bytes when that is set.
//
// With MOCK_MITHRIL_PROBE_FAIL=1, "snapshot show" fails with exit code 1, like
// a client that cannot reach the aggregator.
//
// With MOCK_MITHRIL_DOWNLOAD_HANG=1, "download" emits its progress lines and
// then waits until it is killed, so a test can cancel a download in progress.
//
// With MOCK_MITHRIL_DOWNLOAD_STALL_MS=<n>, "download" repeats its second
// progress line, with the same counts, for n milliseconds before it goes on,
// like a client whose download waits for the network.
//
// With MOCK_MITHRIL_OFFLINE_FILE=<path>, "download" creates that file while
// it stalls and removes it when it goes on, and "snapshot show" fails while
// the file exists, like a client that cannot reach the aggregator while the
// network is gone.
//
// The snapshot's immutable_file_number is set very high (999_999) so the
// behind-ness probe always concludes that a sync is needed when force=false.

use std::env;
use std::fs;
use std::path::Path;
use std::thread::sleep;
use std::time::Duration;

fn get_flag(args: &[String], flag: &str) -> Option<String> {
    args.windows(2).find(|w| w[0] == flag).map(|w| w[1].clone())
}

fn main() {
    let args: Vec<String> = env::args().collect();

    let is_show = args.iter().any(|a| a == "show");
    let is_download = args.iter().any(|a| a == "download");

    let offline_file = env::var("MOCK_MITHRIL_OFFLINE_FILE").ok();

    if is_show {
        if offline_file
            .as_deref()
            .is_some_and(|f| Path::new(f).exists())
        {
            eprintln!("mock-mithril-client: network unavailable");
            std::process::exit(1);
        }
        if let Ok(path) = env::var("MOCK_MITHRIL_SHOW_FILE") {
            fs::write(path, b"").unwrap();
        }
        if env::var("MOCK_MITHRIL_PROBE_FAIL").as_deref() == Ok("1") {
            eprintln!("mock-mithril-client: aggregator unreachable");
            std::process::exit(1);
        }
        // MOCK_CERTIFIED_IMMUTABLE overrides the returned immutable file number;
        // defaults to 999999 so the behind-ness probe always triggers a sync.
        let certified: u64 = env::var("MOCK_CERTIFIED_IMMUTABLE")
            .ok()
            .and_then(|v| v.parse().ok())
            .unwrap_or(999_999);
        // MOCK_SNAPSHOT_SIZE overrides the database size the snapshot states;
        // defaults to 1000 bytes, which any test volume has room for.
        let size: u64 = env::var("MOCK_SNAPSHOT_SIZE")
            .ok()
            .and_then(|v| v.parse().ok())
            .unwrap_or(1000);
        println!(
            r#"{{"beacon":{{"immutable_file_number":{certified}}},"total_db_size_uncompressed":{size}}}"#
        );
        return;
    }

    if is_download {
        let download_dir = get_flag(&args, "--download-dir")
            .expect("mock-mithril-client download requires --download-dir");
        if let Ok(path) = env::var("MOCK_MITHRIL_ARGS_FILE") {
            fs::write(path, serde_json::to_string(&args[1..]).unwrap()).unwrap();
        }

        // Emit JSON progress lines (watchdog reads these from both stdout/stderr).
        let stall_ms: u64 = env::var("MOCK_MITHRIL_DOWNLOAD_STALL_MS")
            .ok()
            .and_then(|v| v.parse().ok())
            .unwrap_or(0);
        for i in 1u64..=5 {
            let line = format!(
                r#"{{"files_downloaded":{i},"files_total":5,"bytes_downloaded":{b},"bytes_total":500,"seconds_elapsed":{s}.0,"step_num":1,"total_steps":4}}"#,
                b = i * 100,
                s = i,
            );
            println!("{line}");
            sleep(Duration::from_millis(20));
            if i == 2 && stall_ms > 0 {
                if let Some(ref file) = offline_file {
                    fs::write(file, b"").unwrap();
                }
                let until = std::time::Instant::now() + Duration::from_millis(stall_ms);
                while std::time::Instant::now() < until {
                    println!("{line}");
                    sleep(Duration::from_millis(100));
                }
                if let Some(ref file) = offline_file {
                    let _ = fs::remove_file(file);
                }
            }
        }
        if env::var("MOCK_MITHRIL_DOWNLOAD_HANG").as_deref() == Ok("1") {
            sleep(Duration::from_secs(300));
        }
        // Emit a verifying-phase progress line.
        println!(
            r#"{{"files_downloaded":5,"files_total":5,"bytes_downloaded":500,"bytes_total":500,"seconds_elapsed":5.0,"step_num":2,"total_steps":4}}"#
        );

        // mithril-client creates a `db/` subdirectory inside --download-dir.
        // Replicate that layout so validate_staged() finds the expected files:
        //   <dir>/db/clean              (file)
        //   <dir>/db/immutable/         (dir)
        //   <dir>/db/ledger/<slot>/     (dir, slot number used by run_converter)
        //   <dir>/db/protocolMagicId   (file)
        let db = Path::new(&download_dir).join("db");
        fs::create_dir_all(db.join("immutable")).unwrap();
        fs::create_dir_all(db.join("ledger").join("12345")).unwrap();
        fs::write(db.join("clean"), b"").unwrap();
        fs::write(db.join("protocolMagicId"), b"764824073").unwrap();

        let start = get_flag(&args, "--start").and_then(|v| v.parse::<u64>().ok());
        let end = get_flag(&args, "--end").and_then(|v| v.parse::<u64>().ok());
        if let (Some(start), Some(end)) = (start, end) {
            let write_trio = |n: u64, content: &str| {
                for ext in ["chunk", "primary", "secondary"] {
                    fs::write(db.join("immutable").join(format!("{n:05}.{ext}")), content).unwrap();
                }
            };
            for n in start..=end {
                write_trio(n, &format!("certified {n}"));
            }
            if args.iter().any(|a| a == "--include-ancillary") {
                write_trio(end + 1, "ancillary");
            }
        }
    }
}
