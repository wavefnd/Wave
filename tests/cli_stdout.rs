// SPDX-License-Identifier: MPL-2.0

use std::process::Command;
use std::{fs::File, io};

const WAVEC: &str = env!("CARGO_BIN_EXE_wavec");

#[test]
fn help_version_and_print_handle_a_closed_stdout_reader() {
    let cases: &[(&[&str], &str)] = &[
        (&["--help"], "Wave Compiler"),
        (&["--version"], "wavec"),
        (&["print", "host-target"], "-"),
        (&["print", "supported-targets", "--format=json"], "["),
    ];
    for (args, expected) in cases {
        let normal = Command::new(WAVEC).args(*args).output().unwrap();
        assert!(normal.status.success(), "{args:?}: {normal:?}");
        assert!(String::from_utf8_lossy(&normal.stdout).contains(expected), "{args:?}: {normal:?}");

        let (reader, writer) = io::pipe().unwrap();
        drop(reader);
        let closed = Command::new(WAVEC).args(*args).stdout(writer).output().unwrap();
        assert!(closed.status.success(), "{args:?}: {closed:?}");
        assert_eq!(closed.stderr, normal.stderr, "{args:?}");
    }
}

#[test]
fn closed_stdout_preserves_usage_error_status_and_diagnostic() {
    let args = ["print", "not-a-wave-print-item"];
    let normal = Command::new(WAVEC).args(args).output().unwrap();
    assert_eq!(normal.status.code(), Some(2), "{normal:?}");
    assert!(!normal.stdout.is_empty(), "{normal:?}");
    assert!(!normal.stderr.is_empty(), "{normal:?}");

    let (reader, writer) = io::pipe().unwrap();
    drop(reader);
    let closed = Command::new(WAVEC).args(args).stdout(writer).output().unwrap();
    assert_eq!(closed.status.code(), normal.status.code(), "{closed:?}");
    assert_eq!(closed.stderr, normal.stderr);
}

#[test]
fn help_reports_other_stdout_errors() {
    let read_only = File::open(WAVEC).unwrap();
    let output = Command::new(WAVEC).arg("--help").stdout(read_only).output().unwrap();
    assert_eq!(output.status.code(), Some(3), "{output:?}");
    assert!(String::from_utf8_lossy(&output.stderr).contains("IO Error"), "{output:?}");
}
