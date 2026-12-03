// SPDX-License-Identifier: MPL-2.0

use std::process::Command;
use std::{fs::File, io};

const WAVE_TOOLS: &str = env!("CARGO_BIN_EXE_wave-tools");

#[test]
fn help_handles_a_closed_stdout_reader() {
    let normal = Command::new(WAVE_TOOLS).arg("--help").output().unwrap();
    assert!(normal.status.success(), "{normal:?}");
    assert!(normal
        .stdout
        .starts_with(b"wave-tools: native Wave build, test and distribution contracts\n"));

    let (reader, writer) = io::pipe().unwrap();
    drop(reader);
    let closed = Command::new(WAVE_TOOLS).arg("--help").stdout(writer).output().unwrap();
    assert!(closed.status.success(), "{closed:?}");
    assert_eq!(closed.stderr, normal.stderr);
}

#[test]
fn exec_preserves_child_status_and_stderr_when_stdout_closes() {
    for capture in [false, true] {
        let mut command = Command::new(WAVE_TOOLS);
        command.args(["exec", "--timeout", "10"]);
        if capture {
            command.arg("--capture");
        }
        command.args(["--", WAVE_TOOLS, "__fixture-process", "bytes"]);

        let normal = command.output().unwrap();
        assert_eq!(normal.status.code(), Some(7), "{normal:?}");
        assert_eq!(normal.stdout, if capture { "�".as_bytes() } else { &[255] });
        assert_eq!(normal.stderr, b"error");

        let (reader, writer) = io::pipe().unwrap();
        drop(reader);
        let closed = command.stdout(writer).output().unwrap();
        assert_eq!(closed.status.code(), normal.status.code(), "{closed:?}");
        assert_eq!(closed.stderr, normal.stderr);

        if capture {
            let read_only = File::open(WAVE_TOOLS).unwrap();
            let failed_write = command.stdout(read_only).output().unwrap();
            assert_eq!(failed_write.status.code(), normal.status.code(), "{failed_write:?}");
            assert!(failed_write.stderr.starts_with(b"error"), "{failed_write:?}");
            assert!(
                String::from_utf8_lossy(&failed_write.stderr)
                    .contains("could not write captured stdout"),
                "{failed_write:?}"
            );
        }
    }
}

#[test]
fn help_reports_other_stdout_errors() {
    let read_only = File::open(WAVE_TOOLS).unwrap();
    let output = Command::new(WAVE_TOOLS).arg("--help").stdout(read_only).output().unwrap();
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert!(output.stderr.starts_with(b"wave-tools: "), "{output:?}");
}
