//! The errors of the `ptscan` binary.

use std::fmt;
use std::io;
use std::net::SocketAddr;

pub(crate) use because::Context;

pub(crate) type Result<T, E = Error> = std::result::Result<T, E>;

/// An error of the `ptscan` binary.
#[derive(because::Error)]
pub(crate) struct Error {
    message: Message,
    source: Option<Box<Source>>,
}

impl Error {
    /// The error with every cause, as `main` reports it.
    pub(crate) fn report(&self) -> Report<'_> {
        Report(self)
    }
}

/// What the binary was doing, or what was wrong, when an [`Error`] happened.
#[derive(because::Message)]
pub(crate) enum Message {
    #[message("building the runtime")]
    BuildingRuntime,
    #[message("finding the database; pass --db")]
    FindingDatabase,
    #[message("Preparing the database")]
    PreparingDatabase,
    #[message("binding {0}")]
    Binding(SocketAddr),
    #[message("Reading the bound address")]
    LocalAddress,
    #[message("Opening the last session")]
    OpeningLastSession,
    #[message("Serving the web UI")]
    Serving,
    #[message("spawning browser")]
    SpawningBrowser,
    #[message("Checking for an update")]
    CheckingUpdate,
    #[message("Installing ptscan {0}")]
    InstallingUpdate(String),
    #[cfg_attr(not(windows), allow(dead_code))]
    #[message("making a window for the tray icon")]
    MakingTrayWindow,
    #[cfg_attr(not(windows), allow(dead_code))]
    #[message("adding the tray icon")]
    AddingTrayIcon,
    #[cfg_attr(not(windows), allow(dead_code))]
    #[message("spawning the tray thread")]
    SpawningTray,
    #[cfg_attr(not(windows), allow(dead_code))]
    #[message("the tray thread ended before showing the icon")]
    TrayEnded,
}

/// The causes an [`Error`] wraps.
#[derive(Debug, because::Source)]
pub(crate) enum Source {
    Ptscan(ptscan::Error),
    Io(io::Error),
    Update(reinstallme::reinstall::Error),
}

/// An [`Error`] with its causes, one per line, as anyhow reported errors
/// returned from `main`.
pub(crate) struct Report<'a>(&'a Error);

impl fmt::Display for Report<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Error: {}", self.0)?;

        let mut causes = Vec::new();
        let mut next = std::error::Error::source(self.0);

        while let Some(cause) = next {
            causes.push(cause);
            next = cause.source();
        }

        match causes.as_slice() {
            [] => {}
            [cause] => write!(f, "\n\nCaused by:\n    {cause}")?,
            causes => {
                write!(f, "\n\nCaused by:")?;

                for (index, cause) in causes.iter().enumerate() {
                    write!(f, "\n    {index}: {cause}")?;
                }
            }
        }

        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use std::io;

    use super::{Context as _, Error, Message};

    #[test]
    fn error_is_send() {
        // The tray thread sends its errors back to the main thread.
        fn assert_send<T: Send + 'static>() {}
        assert_send::<Error>();
    }

    #[test]
    fn report_lists_causes() {
        let error = Err::<(), _>(io::Error::other("refused"))
            .context(Message::Binding(([127, 0, 0, 1], 80).into()))
            .unwrap_err();

        assert_eq!(
            error.report().to_string(),
            "Error: binding 127.0.0.1:80\n\nCaused by:\n    refused"
        );
    }
}
