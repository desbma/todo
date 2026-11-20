//! Interactive task menu TUI

mod app;
mod render;
mod state;
mod update;

pub(crate) use app::run;
pub(crate) use render::{line_to_ansi, styled_task_line};
pub(crate) use state::MenuSource;
#[cfg(test)]
use tasks::Date;

/// Fixed current date for menu tests
#[cfg(test)]
const TEST_TODAY: Date = Date::constant(2026, 3, 18);
