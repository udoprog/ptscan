//! `ptscan update`: replaces the running binary with the latest GitHub release.

use anyhow::Result;
use reinstallme::reinstall::{Check, Event, Reporter, Update};

/// Updates the running ptscan to the latest release, unless it is already up to date.
pub fn update() -> Result<()> {
    let reporter = Reporter::new(|event| {
        if let Event::Downloading { name, version, .. } = event {
            println!("Downloading {name} {version}...");
        }
    });

    let update =
        Update::new("ptscan", "udoprog/ptscan", env!("CARGO_PKG_VERSION")).reporter(reporter);

    match update.check()? {
        Check::UpToDate { current, .. } => println!("ptscan {current} is up to date"),
        Check::Available(pending) => {
            let (from, to) = (pending.current().to_owned(), pending.latest().to_owned());
            pending.install()?;
            println!("ptscan updated from {from} to {to}");
        }
    }

    Ok(())
}
