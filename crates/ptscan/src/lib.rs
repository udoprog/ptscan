//! [<img alt="github" src="https://img.shields.io/badge/github-udoprog/ptscan-8da0cb?style=for-the-badge&logo=github" height="20">](https://github.com/udoprog/ptscan)
//! [<img alt="site" src="https://img.shields.io/badge/site-ptscan-e78ac3?style=for-the-badge" height="20">](https://udoprog.github.io/ptscan)
//! [<img alt="docs.rs" src="https://img.shields.io/badge/docs.rs-ptscan-66c2a5?style=for-the-badge&logoColor=white&logo=data:image/svg+xml;base64,PHN2ZyByb2xlPSJpbWciIHhtbG5zPSJodHRwOi8vd3d3LnczLm9yZy8yMDAwL3N2ZyIgdmlld0JveD0iMCAwIDUxMiA1MTIiPjxwYXRoIGZpbGw9IiNmNWY1ZjUiIGQ9Ik00ODguNiAyNTAuMkwzOTIgMjE0VjEwNS41YzAtMTUtOS4zLTI4LjQtMjMuNC0zMy43bC0xMDAtMzcuNWMtOC4xLTMuMS0xNy4xLTMuMS0yNS4zIDBsLTEwMCAzNy41Yy0xNC4xIDUuMy0yMy40IDE4LjctMjMuNCAzMy43VjIxNGwtOTYuNiAzNi4yQzkuMyAyNTUuNSAwIDI2OC45IDAgMjgzLjlWMzk0YzAgMTMuNiA3LjcgMjYuMSAxOS45IDMyLjJsMTAwIDUwYzEwLjEgNS4xIDIyLjEgNS4xIDMyLjIgMGwxMDMuOS01MiAxMDMuOSA1MmMxMC4xIDUuMSAyMi4xIDUuMSAzMi4yIDBsMTAwLTUwYzEyLjItNi4xIDE5LjktMTguNiAxOS45LTMyLjJWMjgzLjljMC0xNS05LjMtMjguNC0yMy40LTMzLjd6TTM1OCAyMTQuOGwtODUgMzEuOXYtNjguMmw4NS0zN3Y3My4zek0xNTQgMTA0LjFsMTAyLTM4LjIgMTAyIDM4LjJ2LjZsLTEwMiA0MS40LTEwMi00MS40di0uNnptODQgMjkxLjFsLTg1IDQyLjV2LTc5LjFsODUtMzguOHY3NS40em0wLTExMmwtMTAyIDQxLjQtMTAyLTQxLjR2LS42bDEwMi0zOC4yIDEwMiAzOC4ydi42em0yNDAgMTEybC04NSA0Mi41di03OS4xbDg1LTM4Ljh2NzUuNHptMC0xMTJsLTEwMiA0MS40LTEwMi00MS40di0uNmwxMDItMzguMiAxMDIgMzguMnYuNnoiPjwvcGF0aD48L3N2Zz4K" height="20">](https://docs.rs/ptscan)
//!
//! ptscan finds, watches, and edits values in a running program's memory on
//! Windows and Linux, similar to Cheat Engine. It runs as a local server and
//! opens a web interface in your browser.
//!
//! Attach to a running process and scan for a value you see in the program. As
//! that value changes, scan again to narrow the matches down until only the
//! address you want remains, then watch it or write a new value to it. When a
//! program places data at a different address after a restart, a pointer scan
//! finds a chain of references from a loaded module that leads back to it.
//!
//! * **Typed scans.** Scan for integers, floating-point numbers, pointers, text
//!   in standard encodings, and byte arrays. Narrow results with the expression
//!   language below using comparisons, arithmetic, following pointers, and
//!   regular expressions.
//! * **Pointer scans.** Find module-relative pointer paths (chains of offsets
//!   from a loaded module) so you can locate values that move between restarts.
//! * **Parallel scans.** Scans run in parallel across readable memory regions,
//!   with exact-value initial scans searched in batches.
//! * **Browser interface.** Runs as a local server with an embedded web UI, so
//!   there is no separate desktop GUI toolkit to install.
//! * **Single binary and Rust library.** Ships as one native binary per
//!   platform, built on the [`ptscan-core`](https://docs.rs/ptscan-core)
//!   library if you want to embed scanning in your own tools.
//!
//! <br>
//!
//! ## Install
//!
//! On Linux (`x86_64`), install the latest release into `~/.local/bin` (set
//! `PTSCAN_INSTALL_DIR` to change it):
//!
//! ```sh
//! curl -fsSL https://udoprog.github.io/ptscan/install.sh | sh
//! ```
//!
//! On Windows, download the zip from the
//! [GitHub releases](https://github.com/udoprog/ptscan/releases).
//!
//! To update an existing installation to the latest release:
//!
//! ```sh
//! ptscan update
//! ```
//!
//! <br>
//!
//! ## Usage
//!
//! `ptscan` serves the web UI and its websocket API (at `/ws`) on
//! `127.0.0.1:7431`, and opens the UI in the default browser on launch:
//!
//! ```sh
//! ptscan [--bind ADDR] [--db PATH] [--no-browser] [--no-tray]
//! ```
//!
//! Run `ptscan update` to replace the binary with the latest GitHub release.
//!
//! Settings are kept in an SQLite database, created on first start:
//! `$XDG_DATA_HOME/ptscan/ptscan.db` (or `~/.local/share/ptscan/ptscan.db`) on
//! Linux and `%LOCALAPPDATA%\ptscan\ptscan.db` on Windows. `--db` uses another
//! file. Scan results are never stored; scanning again rebuilds them.
//!
//! Work is kept in _sessions_: named workspaces holding the process they
//! target, the scan form, the pointer-scan settings and the watches of the
//! scratch list, saved as they change.
//! The session that was open last is opened again at start-up, and a
//! `Default` one is created when there are none. A session remembers its
//! process by name, so opening it does not attach; the UI offers to attach to
//! a running process of that name instead. Switching sessions detaches and
//! drops the scan and pointer-scan results.
//!
//! On Windows it also shows a notification area icon whose menu opens the UI,
//! shows the attached process and quits the server; `--no-tray` leaves it out.
//!
//! Scans and watches select values using _filters_, the expression language
//! described below.
//!
//! On Linux, reading another process's memory needs ptrace access to it, such
//! as `kernel.yama.ptrace_scope = 0` or `CAP_SYS_PTRACE`. See
//! [Linux](https://github.com/udoprog/ptscan#linux) for details.
//!
//! <br>
//!
//! ## Building
//!
//! The server embeds the web UI built by [trug](https://github.com/udoprog/trug), so build
//! the UI first (it needs the `wasm32-unknown-unknown` target):
//!
//! ```sh
//! trug build --release
//! cargo build --release -p ptscan
//! ```
//!
//! A release build fails without the first step; a debug build still builds,
//! but serves a page saying the UI is missing. Releases are packaged for Linux (`.tar.gz`) and Windows
//! (`.zip`) by [kick](https://github.com/udoprog/kick).
//!
//! For development, run the server and serve the UI with `trug serve`, which
//! proxies `/ws` to the server:
//!
//! ```sh
//! cargo run -p ptscan -- --no-browser --dev-origin http://127.0.0.1:8080
//! trug serve
//! ```
//!
//! <br>
//!
//! ## Types
//!
//! All expressions support the following types:
//!
//! * `none` - The special `none` type. Any value of this type is _undefined_. See the section below for more details.
//! * `pointer` -  A pointer value, who's size depends on the process being attached to.
//! * `u8` - An unsigned 8-bit number.
//! * `i8` - A signed 8-bit number.
//! * `u16` - An unsigned 16-bit number.
//! * `i16` - A signed 16-bit number.
//! * `u32` - An unsigned 32-bit number.
//! * `i32` - A signed 32-bit number.
//! * `u64` - An unsigned 64-bit number.
//! * `i64` - A signed 64-bit number.
//! * `u128` - An unsigned 128-bit number.
//! * `i128` - A signed 128-bit number.
//! * `f32` - A 32-bit floating point number.
//! * `f64` - A 64-bit floating point number.
//! * `string` - A null-terminated string with the default encoding (`utf-8`).
//! * `string/<encoding>` - A null-terminated string with the specified `<encoding>`, as per [the whatwg Encoding standard](https://encoding.spec.whatwg.org/#names-and-labels).
//! * `bytes` - An unsized byte array.
//! * `bytes/<len>` - A byte array of length `<len>`.
//!
//! <br>
//!
//! #### The `none` type
//!
//! The `none` type is a special type which any value can assume.
//!
//! Any comparison (`==`, `!=`, `<`, `>`, ..) _except_ `value is none` or `value is not none` is `false`.
//!
//! Any expression (`+`, `-`, `*`, `/`) involving a value of the `none` type results in another `none` type.
//! For example, `*value + 1` would be `none` if `*value` is not a valid pointer.
//!
//! A value of type `none` still retains the old type information to make sure it can be successfully refresh if needed.
//! Therefore you'll see things like:
//!
//! ```text
//! none(u128)
//! ```
//!
//! Which means that an expression which was expected to evaluate to a `u128` value, evaluated to `none`.
//!
//! <br>
//!
//! #### The type of `value`
//!
//! A first scan searches for values of one type, which comes from how the filter uses `value`:
//!
//! * A type which is spelled out, like `5u64`, `value as u64` or `value is u64`, goes before the default type of a
//!   literal, wherever each of them is. Both `value - 1 == 5u64` and `value != 0 and value == 5u64` search for `u64`.
//! * What is dereferenced is a `pointer`, like `value` in `*(value + 4) == 5`.
//! * With literals of both default number types, `f32` goes before `u32`, like in `value > 1 and value < 5.5`.
//! * `is none` and `is not none` say nothing about the type.
//!
//! Using `value` as two different types, like in `value == 1u32 or value == 1u64`, is an error.
//!
//! <br>
//!
//! ## Value Expressions
//!
//! Value expressions resolve to a specific _value_ in memory.
//! The take the following forms (the earlier it is listed, the higher its precedence):
//!
//! * `value` - The current as-we-are-scanning value of the memory location.
//! * `initial` - The initial value of the memory location, from the initial scan.
//! * `last` - The last value of the memory location, from the previous scan.
//! * `<number>` - A whole number literal. Default type is `u32`.
//!   * Example: `42`
//! * `<decimal>` - A decimal number literal. Default type is `f32`.
//!   * Example: `42.42`
//! * `<string>` - A string literal. Default type is `string/utf-8`.
//!   * Example: `"ui_boot"`
//! * `(<value>)` - Override default precedence.
//! * `*<value>` - Dereference the given value. This treats it as an address and follows the pointer.
//!   * Example: `*value`
//! * `&<value>` - Take the address of the given value. _not every value has an address_, like `&(value + 42)` is not valid.
//!   * Example: `&value`
//!   * Example: `*(&value + 0x40)`
//! * `<value> as <ty>` - Explicitly treat the value of `<value>` as the type `<ty>`.
//!   * Example: `value as u64`
//!   * Example: `value as u128 == 1`
//! * `<value> * <value>` - Multiply two values from each other.
//!   * Example: `value * 42`
//! * `<value> / <value>` - Divide two values.
//!   * Example: `value / 42`
//! * `<value> + <value>` - Add two values together.
//!   * Example: `value + 42`
//! * `<value> - <value>` - Subtract two values from each other.
//!   * Example: `value - 42`
//!
//! <br>
//!
//! ## Filters
//!
//! <br>
//!
//! #### Regular expressions `<a> ~ <b>`
//!
//! Test if `<a>` matches the regular expression specified in `<b>`.
//!
//! <br>
//!
//! #### Equality `<a> == <b>`
//!
//! Checks that `<a>` is equal to value `<b>`.
//!
//! For the initial scan, this allows for the following optimization:
//! * `value == 42` - scan in batches for the exact memory pattern of `42`
//!
//! <br>
//!
//! #### Non-equality `<a> != <b>`
//!
//! Checks that `<a>` is _not_ equal to value `<b>`.
//!
//! For the initial scan, this allows for the following optimization:
//! * `value != 0` - scans for non-zero memory addresses.
//!
//! <br>
//!
//! #### Less than `<a> < <b>`
//!
//! Checks that `<a>` is less than value `<b>`.
//!
//! For the initial scan, this allows for the following optimization:
//! * `value < 0` - scans for non-zero memory addresses.
//!
//! <br>
//!
//! #### Less than or equal `<a> <= <b>`
//!
//! Checks that `<a>` is less or equal to the value `<b>`.
//!
//! For the initial scan, this allows for the following optimization:
//! * `value <= 1` - scans for non-zero memory addresses.
//!
//! <br>
//!
//! #### Greater than `<a> > <b>`
//!
//! Checks that `<a>` is greater than the value `<b>`.
//!
//! For the initial scan, this allows for the following optimization:
//! * `value > 0` - scans for non-zero memory addresses.
//!
//! <br>
//!
//! #### Greater than or equal `<a> >= <b>`
//!
//! Checks that `<a>` is greater than or equal to the value `<b>`.
//!
//! For the initial scan, this allows for the following optimization:
//! * `value >= 1` - scans for non-zero memory addresses.
//!
//! <br>
//!
//! ## Linux
//!
//! On Linux, ptscan reads process memory with `process_vm_readv`, falling back to
//! `/proc/<pid>/mem`. Both need ptrace access to the target process:
//!
//! * With `kernel.yama.ptrace_scope = 0`, any process owned by the same user can be
//!   read. Set it with `sudo sysctl kernel.yama.ptrace_scope=0`, and put
//!   `kernel.yama.ptrace_scope = 0` in a file under `/etc/sysctl.d/` to keep it
//!   across reboots.
//! * With the common default of `1`, only processes started by ptscan can be read.
//! * Processes owned by other users, or any process under `ptrace_scope = 2`, need
//!   `CAP_SYS_PTRACE`: run ptscan as root or grant it with
//!   `sudo setcap cap_sys_ptrace=ep /path/to/ptscan`.
//! * `ptrace_scope = 3` forbids reading other processes entirely.
//!
//! <br>
//!
//! ## License
//!
//! This project bundles Adwaita icons parts of the GNOME Project under the Creative
//! Commons Attribution-Share Alike 3.0 license (see [licenses](https://github.com/udoprog/ptscan/tree/main/licenses)).
//!
//! You can find them at <https://www.gnome.org>.

pub mod db;
mod export;
mod files;
mod origin;

pub use self::db::Db;
pub use self::files::Places;
pub use self::origin::DevOrigin;
mod pointer_scan;
mod process_information;
mod scan;
mod scratch;
mod session;
pub mod web;

use std::sync::{Arc, Mutex, MutexGuard, PoisonError, RwLock, RwLockReadGuard, RwLockWriteGuard};
use std::time::Instant;

use anyhow::{Result, anyhow};
use axum::Router;
use axum::extract::State;
use axum::extract::ws::{WebSocket, WebSocketUpgrade};
use axum::middleware;
use axum::response::Response;
use axum::routing::any;
use musli_web::{axum08, ws};
use ptscan_core::ProcessHandle;
use tokio::net::TcpListener;
use tokio::sync::watch;

/// State shared by every connection.
pub struct Shared {
    handle: Mutex<Option<Arc<RwLock<ProcessHandle>>>>,
    state: watch::Sender<api::AttachState>,
    generations: Mutex<scan::Generations>,
    scan_state: watch::Sender<api::ScanState>,
    progress: watch::Sender<api::ScanProgress>,
    scratch: Mutex<scratch::Scratch>,
    /// When modules were last loaded to resolve scratch entries.
    modules_loaded: Mutex<Option<Instant>>,
    scratch_list: watch::Sender<api::ScratchList>,
    pointer_results: Mutex<pointer_scan::PointerResults>,
    pointer_scan_state: watch::Sender<api::PointerScanState>,
    pointer_progress: watch::Sender<api::PointerScanProgress>,
    pool: Arc<rayon::ThreadPool>,
    rescan_copy_limit: usize,
    dev_origins: Vec<DevOrigin>,
    db: Option<Db>,
    session_state: watch::Sender<api::SessionState>,
    /// Held while a session change is written, so that the database and
    /// `session_state` change together.
    session_lock: tokio::sync::Mutex<()>,
    places: Places,
}

impl Default for Shared {
    fn default() -> Self {
        Self {
            handle: Mutex::new(None),
            state: watch::Sender::new(api::AttachState::default()),
            generations: Mutex::default(),
            scan_state: watch::Sender::new(api::ScanState::default()),
            progress: watch::Sender::new(api::ScanProgress::default()),
            scratch: Mutex::default(),
            modules_loaded: Mutex::default(),
            scratch_list: watch::Sender::new(api::ScratchList::default()),
            pointer_results: Mutex::default(),
            pointer_scan_state: watch::Sender::new(api::PointerScanState::default()),
            pointer_progress: watch::Sender::new(api::PointerScanProgress::default()),
            pool: Arc::new(
                rayon::ThreadPoolBuilder::new()
                    .build()
                    .expect("building scan thread pool"),
            ),
            rescan_copy_limit: 100_000_000,
            dev_origins: Vec::new(),
            db: None,
            session_state: watch::Sender::new(api::SessionState::default()),
            session_lock: tokio::sync::Mutex::new(()),
            places: Places::default(),
        }
    }
}

fn lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex.lock().unwrap_or_else(PoisonError::into_inner)
}

fn read<T>(lock: &RwLock<T>) -> RwLockReadGuard<'_, T> {
    lock.read().unwrap_or_else(PoisonError::into_inner)
}

fn write<T>(lock: &RwLock<T>) -> RwLockWriteGuard<'_, T> {
    lock.write().unwrap_or_else(PoisonError::into_inner)
}

impl Shared {
    /// Generations of more bytes than this are rescanned in place rather than
    /// copied, which means the rescan cannot be undone.
    pub fn with_rescan_copy_limit(mut self, bytes: usize) -> Self {
        self.rescan_copy_limit = bytes;
        self
    }

    /// Run scans on `pool` instead of a pool of its own.
    pub fn with_pool(mut self, pool: Arc<rayon::ThreadPool>) -> Self {
        self.pool = pool;
        self
    }

    /// Also accept websocket connections from pages served at `origin`.
    pub fn with_dev_origin(mut self, origin: DevOrigin) -> Self {
        self.dev_origins.push(origin);
        self
    }

    /// Keep settings in `db`.
    pub fn with_db(mut self, db: Db) -> Self {
        self.db = Some(db);
        self
    }

    /// Offer `places` as shortcuts when browsing for files.
    pub fn with_places(mut self, places: Places) -> Self {
        self.places = places;
        self
    }

    pub fn db(&self) -> Option<&Db> {
        self.db.as_ref()
    }

    pub fn attach_state(&self) -> api::AttachState {
        self.state.borrow().clone()
    }

    pub fn subscribe_attach_state(&self) -> watch::Receiver<api::AttachState> {
        self.state.subscribe()
    }

    fn attach(&self, pid: u32) -> Result<(api::AttachState, api::SessionTarget)> {
        let mut handle = ProcessHandle::open(pid)?
            .ok_or_else(|| anyhow!("process {pid} does not exist or cannot be opened"))?;

        // A process which is still starting may not have its modules listed
        // yet; they are then loaded once a scan or scratch entry needs them.
        if let Err(error) = handle.refresh_modules() {
            tracing::warn!("Loading the modules of process {pid}: {error:#}");
        }

        let name = handle.name.to_string_lossy().into_owned();

        let target = api::SessionTarget {
            name: name.clone(),
            path: handle
                .modules
                .process_file_name
                .as_ref()
                .map(|path| path.to_string_lossy().into_owned()),
        };

        let state = api::AttachState {
            process: Some(api::ProcessInfo {
                pid,
                name: Some(name),
            }),
        };

        let mut current = lock(&self.handle);
        *current = Some(Arc::new(RwLock::new(handle)));
        *lock(&self.modules_loaded) = Some(Instant::now());
        self.reset_scan();
        self.reset_pointer_scan();
        self.state.send_replace(state.clone());
        Ok((state, target))
    }

    fn detach(&self) -> api::AttachState {
        let mut current = lock(&self.handle);

        if current.take().is_some() {
            self.reset_scan();
            self.reset_pointer_scan();
            self.state.send_replace(api::AttachState::default());
        }

        api::AttachState::default()
    }
}

pub fn list_processes() -> Result<api::ListProcessesResponse> {
    let mut response = api::ListProcessesResponse::default();

    for pid in ptscan_core::processes()? {
        let result = ptscan_core::Process::builder()
            .query_information()
            .vm_read()
            .build(pid)
            .and_then(|p| Ok(p.module_base_name()?));

        match result {
            Ok(name) => response.processes.push(api::ProcessInfo {
                pid,
                name: name.into_string().ok(),
            }),
            Err(e) if e.is_process_unavailable() => {}
            Err(e) => response.errors.push(format!("process {pid}: {e:#}")),
        }
    }

    Ok(response)
}

/// The router; it must be served with [`origin::Connection`] connect info,
/// as [`serve`] does.
fn router(shared: Arc<Shared>) -> Router {
    Router::new()
        .route("/ws", any(handler).with_state(shared.clone()))
        .fallback(axum::routing::get(web::handler))
        .layer(middleware::from_fn_with_state(shared, origin::check))
}

pub async fn serve(listener: TcpListener, shared: Arc<Shared>) -> Result<()> {
    serve_until(listener, shared, std::future::pending()).await
}

/// Serve until `shutdown` completes, then stop accepting connections and wait
/// for open requests to finish.
pub async fn serve_until(
    listener: TcpListener,
    shared: Arc<Shared>,
    shutdown: impl Future<Output = ()> + Send + 'static,
) -> Result<()> {
    let service = router(shared).into_make_service_with_connect_info::<origin::Connection>();
    axum::serve(listener, service)
        .with_graceful_shutdown(shutdown)
        .await?;
    Ok(())
}

async fn handler(ws: WebSocketUpgrade, State(shared): State<Arc<Shared>>) -> Response {
    ws.on_upgrade(move |socket| async move {
        if let Err(error) = run(socket, shared).await {
            tracing::error!("Websocket error: {error:#}");
        }
    })
}

async fn run(socket: WebSocket, shared: Arc<Shared>) -> Result<()> {
    let mut state = shared.state.subscribe();
    let mut scan_state = shared.scan_state.subscribe();
    let mut progress = shared.progress.subscribe();
    let mut scratch = shared.scratch_list.subscribe();
    let mut pointer_state = shared.pointer_scan_state.subscribe();
    let mut pointer_progress = shared.pointer_progress.subscribe();
    let mut session_state = shared.session_state.subscribe();
    let handler = Handler {
        shared: shared.clone(),
    };

    let mut server = axum08::server(socket, handler).connect().await?;

    loop {
        tokio::select! {
            changed = state.changed() => {
                if changed.is_err() {
                    break;
                }

                let event = state.borrow_and_update().clone();
                server.broadcast(event)?;
            }
            changed = scan_state.changed() => {
                if changed.is_err() {
                    break;
                }

                let event = scan_state.borrow_and_update().clone();
                server.broadcast(event)?;
            }
            changed = progress.changed() => {
                if changed.is_err() {
                    break;
                }

                let event = progress.borrow_and_update().clone();
                server.broadcast(event)?;
            }
            changed = scratch.changed() => {
                if changed.is_err() {
                    break;
                }

                let event = scratch.borrow_and_update().clone();
                server.broadcast(event)?;
            }
            changed = pointer_state.changed() => {
                if changed.is_err() {
                    break;
                }

                let event = pointer_state.borrow_and_update().clone();
                server.broadcast(event)?;
            }
            changed = pointer_progress.changed() => {
                if changed.is_err() {
                    break;
                }

                let event = pointer_progress.borrow_and_update().clone();
                server.broadcast(event)?;
            }
            changed = session_state.changed() => {
                if changed.is_err() {
                    break;
                }

                let event = session_state.borrow_and_update().clone();
                server.broadcast(event)?;
            }
            result = server.run() => {
                result?;
                break;
            }
        }
    }

    Ok(())
}

#[derive(Clone)]
struct Handler {
    shared: Arc<Shared>,
}

impl ws::Handler for Handler {
    type Id = api::Request;
    type Response = Result<bool>;

    async fn handle(
        &self,
        id: Self::Id,
        incoming: &mut ws::Incoming<'_>,
        outgoing: &mut ws::Outgoing<'_>,
    ) -> Self::Response {
        match id {
            api::Request::ListProcesses => {
                let response = tokio::task::spawn_blocking(list_processes).await??;
                outgoing.write(response);
            }
            api::Request::Attach => {
                let Some(request) = incoming.read::<api::AttachRequest>() else {
                    return Ok(false);
                };

                let shared = self.shared.clone();
                let result =
                    tokio::task::spawn_blocking(move || shared.attach(request.pid)).await?;

                let response = match result {
                    Ok((state, target)) => {
                        if let Err(error) = self.shared.set_target(target).await {
                            tracing::warn!("Recording the session's target: {error:#}");
                        }

                        api::AttachResponse { state, error: None }
                    }
                    Err(e) => api::AttachResponse {
                        state: self.shared.attach_state(),
                        error: Some(format!("{e:#}")),
                    },
                };

                outgoing.write(response);
            }
            api::Request::Detach => {
                outgoing.write(self.shared.detach());
            }
            api::Request::GetAttachState => {
                outgoing.write(self.shared.attach_state());
            }
            api::Request::Scan => {
                let Some(request) = incoming.read::<api::ScanRequest>() else {
                    return Ok(false);
                };

                let shared = self.shared.clone();
                let response =
                    tokio::task::spawn_blocking(move || shared.start_scan(request)).await?;
                outgoing.write(response);
            }
            api::Request::CancelScan => {
                outgoing.write(self.shared.cancel_scan());
            }
            api::Request::ResetScan => {
                outgoing.write(self.shared.reset_scan());
            }
            api::Request::UndoScan => {
                outgoing.write(self.shared.undo_scan());
            }
            api::Request::RedoScan => {
                outgoing.write(self.shared.redo_scan());
            }
            api::Request::GetScanState => {
                outgoing.write(self.shared.scan_state());
            }
            api::Request::ScanResults => {
                let Some(request) = incoming.read::<api::ScanResultsRequest>() else {
                    return Ok(false);
                };

                let shared = self.shared.clone();
                let result = tokio::task::spawn_blocking(move || {
                    shared.scan_results(request.offset, request.limit)
                })
                .await?;

                let response = result.unwrap_or_else(|e| api::ScanResultsResponse {
                    offset: request.offset,
                    error: Some(format!("{e:#}")),
                    ..Default::default()
                });

                outgoing.write(response);
            }
            api::Request::RemoveScanResults => {
                let Some(request) = incoming.read::<api::RemoveScanResultsRequest>() else {
                    return Ok(false);
                };

                let shared = self.shared.clone();
                let response = tokio::task::spawn_blocking(move || {
                    shared.remove_scan_results(&request.addresses)
                })
                .await?;
                outgoing.write(response);
            }
            api::Request::WriteScanValue => {
                let Some(request) = incoming.read::<api::WriteScanValueRequest>() else {
                    return Ok(false);
                };

                let shared = self.shared.clone();
                let response =
                    tokio::task::spawn_blocking(move || shared.write_scan_value(request)).await?;
                outgoing.write(response);
            }
            api::Request::GetScratch => {
                let shared = self.shared.clone();
                outgoing.write(tokio::task::spawn_blocking(move || shared.scratch()).await?);
            }
            api::Request::AddScratch => {
                let Some(request) = incoming.read::<api::AddScratchRequest>() else {
                    return Ok(false);
                };

                outgoing.write(self.shared.add_scratch(request).await?);
            }
            api::Request::EditScratch => {
                let Some(request) = incoming.read::<api::EditScratchRequest>() else {
                    return Ok(false);
                };

                outgoing.write(self.shared.edit_scratch(request).await?);
            }
            api::Request::WriteScratchValue => {
                let Some(request) = incoming.read::<api::WriteScratchValueRequest>() else {
                    return Ok(false);
                };

                let shared = self.shared.clone();
                let response =
                    tokio::task::spawn_blocking(move || shared.write_scratch_value(request))
                        .await?;
                outgoing.write(response);
            }
            api::Request::RemoveScratch => {
                let Some(request) = incoming.read::<api::RemoveScratchRequest>() else {
                    return Ok(false);
                };

                outgoing.write(self.shared.remove_scratch(request.ids).await?);
            }
            api::Request::ReorderScratch => {
                let Some(request) = incoming.read::<api::ReorderScratchRequest>() else {
                    return Ok(false);
                };

                outgoing.write(self.shared.reorder_scratch(request.ids).await?);
            }
            api::Request::SaveScratch => {
                let Some(request) = incoming.read::<api::SaveScratchRequest>() else {
                    return Ok(false);
                };

                outgoing.write(self.shared.save_scratch_file(request.path).await?);
            }
            api::Request::LoadScratch => {
                let Some(request) = incoming.read::<api::LoadScratchRequest>() else {
                    return Ok(false);
                };

                outgoing.write(self.shared.load_scratch_file(request).await?);
            }
            api::Request::PointerScan => {
                let Some(request) = incoming.read::<api::PointerScanRequest>() else {
                    return Ok(false);
                };

                let saved = self
                    .shared
                    .set_pointer_scan_settings(request.settings.clone())
                    .await;

                if let Some(error) = saved.error {
                    outgoing.write(api::PointerScanResponse { error: Some(error) });
                    return Ok(true);
                }

                let shared = self.shared.clone();
                let response = tokio::task::spawn_blocking(move || {
                    shared.start_pointer_scan(request.id, request.settings)
                })
                .await?;
                outgoing.write(response);
            }
            api::Request::SavePointerScan => {
                let Some(request) = incoming.read::<api::SavePointerScanRequest>() else {
                    return Ok(false);
                };

                let shared = self.shared.clone();
                let response =
                    tokio::task::spawn_blocking(move || shared.save_pointer_scan(request.path))
                        .await?;
                outgoing.write(response);
            }
            api::Request::LoadPointerScan => {
                let Some(request) = incoming.read::<api::LoadPointerScanRequest>() else {
                    return Ok(false);
                };

                let shared = self.shared.clone();
                let response =
                    tokio::task::spawn_blocking(move || shared.load_pointer_scan(request.path))
                        .await?;
                outgoing.write(response);
            }
            api::Request::CancelPointerScan => {
                outgoing.write(self.shared.cancel_pointer_scan());
            }
            api::Request::GetPointerScanState => {
                outgoing.write(self.shared.pointer_scan_state());
            }
            api::Request::PointerScanResults => {
                let Some(request) = incoming.read::<api::PointerScanResultsRequest>() else {
                    return Ok(false);
                };

                let shared = self.shared.clone();
                let response = tokio::task::spawn_blocking(move || {
                    shared.pointer_scan_results(request.offset, request.limit)
                })
                .await?;
                outgoing.write(response);
            }
            api::Request::GetProcessInformation => {
                let Some(request) = incoming.read::<api::ProcessInformationRequest>() else {
                    return Ok(false);
                };

                let shared = self.shared.clone();
                let response = tokio::task::spawn_blocking(move || {
                    shared.process_information(&request.filter)
                })
                .await?;
                outgoing.write(response);
            }
            api::Request::GetSessionState => {
                outgoing.write(self.shared.session_state());
            }
            api::Request::CreateSession => {
                let Some(request) = incoming.read::<api::CreateSessionRequest>() else {
                    return Ok(false);
                };

                outgoing.write(self.shared.create_session(&request.name).await);
            }
            api::Request::RenameSession => {
                let Some(request) = incoming.read::<api::RenameSessionRequest>() else {
                    return Ok(false);
                };

                outgoing.write(self.shared.rename_session(request.id, &request.name).await);
            }
            api::Request::OpenSession => {
                let Some(request) = incoming.read::<api::OpenSessionRequest>() else {
                    return Ok(false);
                };

                outgoing.write(self.shared.open_session(request.id).await);
            }
            api::Request::DeleteSession => {
                let Some(request) = incoming.read::<api::DeleteSessionRequest>() else {
                    return Ok(false);
                };

                outgoing.write(self.shared.delete_session(request.id).await);
            }
            api::Request::SetScanForm => {
                let Some(request) = incoming.read::<api::SetScanFormRequest>() else {
                    return Ok(false);
                };

                outgoing.write(self.shared.set_scan_form(request.form).await);
            }
            api::Request::SetPointerScanSettings => {
                let Some(request) = incoming.read::<api::SetPointerScanSettingsRequest>() else {
                    return Ok(false);
                };

                outgoing.write(
                    self.shared
                        .set_pointer_scan_settings(request.settings)
                        .await,
                );
            }
            api::Request::SetLayout => {
                let Some(request) = incoming.read::<api::SetLayoutRequest>() else {
                    return Ok(false);
                };

                outgoing.write(self.shared.set_layout(request.layout).await);
            }
            api::Request::ListDirectory => {
                let Some(request) = incoming.read::<api::ListDirectoryRequest>() else {
                    return Ok(false);
                };

                let shared = self.shared.clone();
                let response = tokio::task::spawn_blocking(move || {
                    files::list_directory(request.path.as_deref(), request.nearest, &shared.places)
                })
                .await?;
                outgoing.write(response);
            }
            _ => return Ok(false),
        }

        Ok(true)
    }
}
