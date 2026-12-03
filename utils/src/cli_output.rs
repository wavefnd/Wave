// SPDX-License-Identifier: MPL-2.0

use std::io::{self, ErrorKind, Stdout, Write};

/// CLI output can be discarded after the downstream reader closes the pipe.
/// Other write errors still reach the command's normal error handler.
pub struct CliStdout {
    output: Stdout,
    closed: bool,
}

pub fn stdout() -> CliStdout {
    CliStdout { output: io::stdout(), closed: false }
}

impl Write for CliStdout {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        if self.closed {
            return Ok(bytes.len());
        }
        match self.output.write(bytes) {
            Err(error) if error.kind() == ErrorKind::BrokenPipe => {
                self.closed = true;
                Ok(bytes.len())
            },
            result => result,
        }
    }

    fn flush(&mut self) -> io::Result<()> {
        if self.closed {
            return Ok(());
        }
        match self.output.flush() {
            Err(error) if error.kind() == ErrorKind::BrokenPipe => {
                self.closed = true;
                Ok(())
            },
            result => result,
        }
    }
}
