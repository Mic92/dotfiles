//! Timestamped progress lines for `--verbose`, shared by all threads so
//! the stages of one command line up on a single clock.

use std::time::Instant;

#[derive(Clone, Copy)]
pub struct Trace {
    started: Instant,
    on: bool,
}

impl Trace {
    pub fn new(on: bool) -> Self {
        Trace {
            started: Instant::now(),
            on,
        }
    }

    pub fn log(&self, msg: &str) {
        if self.on {
            println!("{:8.2} {msg}", self.started.elapsed().as_secs_f32());
        }
    }
}
