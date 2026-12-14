# The ptscan manual

ptscan finds, watches, and edits values in a running program's memory on
Windows and Linux.

## Installing

On Linux (`x86_64`), install the latest release into `~/.local/bin`:

```sh
curl -fsSL https://udoprog.github.io/ptscan/install.sh | sh
```

Set `PTSCAN_INSTALL_DIR` to install into another directory, and
`PTSCAN_VERSION` to install another release than the latest.

On Windows, download the zip from the
[releases](https://github.com/udoprog/ptscan/releases).

## Running

```sh
ptscan
```

This starts a local server and opens its web interface in your browser.
