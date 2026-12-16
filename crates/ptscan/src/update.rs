//! `ptscan update`: replaces the running binary with the latest GitHub release.

use reinstallme::reinstall::{Check, Event, Reporter, Update};

use crate::main_error::{Context as _, Message, Result};

/// Updates the running ptscan to the latest release, unless it is already up to date.
pub fn update() -> Result<()> {
    let reporter = Reporter::new(|event| {
        if let Event::Downloading { name, version, .. } = event {
            println!("Downloading {name} {version}...");
        }
    });

    let update =
        Update::new("ptscan", "udoprog/ptscan", env!("CARGO_PKG_VERSION")).reporter(reporter);

    match update.check().context(Message::CheckingUpdate)? {
        Check::UpToDate { current, .. } => println!("ptscan {current} is up to date"),
        Check::Available(pending) => {
            let (from, to) = (pending.current().to_owned(), pending.latest().to_owned());
            pending
                .install()
                .with_context(|| Message::InstallingUpdate(to.clone()))?;
            println!("ptscan updated from {from} to {to}");
        }
    }

    Ok(())
}
