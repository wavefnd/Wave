// SPDX-License-Identifier: MPL-2.0

use std::io::{self, ErrorKind, Write};
#[cfg(unix)]
use std::os::fd::AsFd;

#[cfg(unix)]
type Output = std::fs::File;
#[cfg(not(unix))]
type Output = io::Stdout;

/// CLI output can be discarded after the downstream reader closes the pipe.
/// Other write errors still reach the command's normal error handler.
pub struct CliStdout {
    output: Output,
    closed: bool,
}

pub fn stdout() -> io::Result<CliStdout> {
    // Rust's Unix Stdout discards EBADF. Write through an owned duplicate
    // so that invalid and read-only stdout descriptors surface as errors.
    #[cfg(unix)]
    let output = Output::from(io::stdout().as_fd().try_clone_to_owned()?);
    #[cfg(not(unix))]
    let output = io::stdout();
    Ok(CliStdout { output, closed: false })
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
