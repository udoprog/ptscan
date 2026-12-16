//! The errors of the ptscan server.

use std::io;
use std::num::TryFromIntError;
use std::path::PathBuf;
use std::string::FromUtf8Error;

use api::ConfigKey;
use ptscan_core::Address;

pub(crate) use because::Context;

/// Result type used across ptscan.
pub type Result<T, E = Error> = std::result::Result<T, E>;

/// An error of the ptscan server. With `{:#}` it is formatted with every
/// cause, separated by `: `.
#[derive(because::Error)]
pub struct Error {
    #[error(boxed)]
    message: Box<Message>,
    source: Option<Box<Source>>,
}

/// What ptscan was doing, or what was wrong, when an [`Error`] happened.
#[derive(because::Message)]
pub(crate) enum Message {
    // --- Processes ---
    #[message("Listing processes")]
    ListingProcesses,
    #[message("Opening process {0}")]
    OpeningProcess(u32),
    #[message("process {0} does not exist or cannot be opened")]
    MissingProcess(u32),
    #[message("Loading modules")]
    LoadingModules,
    #[message("Loading threads")]
    LoadingThreads,
    #[message("failed to get information on modules")]
    ModuleInformation,
    #[message("failed to get information on threads")]
    ThreadInformation,
    #[message("failed to get memory information")]
    MemoryInformation,
    #[message("failed to suspend process")]
    SuspendingProcess,
    #[message("failed to resume process")]
    ResumingProcess,

    // --- Scans ---
    #[message("Inferring the filter's type")]
    FilterType,
    #[message("Inferring the value's type")]
    ValueType,
    #[message("cannot determine type of value")]
    UnknownValueType,
    #[message("Preparing scan results")]
    PreparingResults,
    #[message("Scanning")]
    Scanning,
    #[message("Rescanning")]
    Rescanning,

    // --- Pointers and memory ---
    #[message("Following pointer `{0}`")]
    FollowingPointer(String),
    #[message("failed to follow pointer `{0}` to an address")]
    PointerUnfollowed(String),
    #[message("pointer `{0}` does not follow to an address")]
    PointerNoAddress(String),
    #[message("value `{0}` cannot be encoded")]
    ValueNotEncodable(String),
    #[message("Writing {len} bytes at {address}")]
    WritingMemory { len: usize, address: Address },
    #[message("could not write {len} bytes at {address}")]
    MemoryNotWritten { len: usize, address: Address },
    #[message("Preparing the pointer scan")]
    PreparingPointerScan,
    #[message("Scanning for pointers")]
    ScanningPointers,
    #[message("Building references")]
    BuildingReferences,
    #[message("Scanning for paths")]
    ScanningPaths,
    #[message("Scanning for back references")]
    ScanningBackreferences,
    #[message("The {0} setting is out of range")]
    SettingOutOfRange(&'static str),

    // --- Server ---
    #[message("Accepting connections")]
    Accepting,
    #[message("Connecting the websocket")]
    ConnectingWebsocket,
    #[message("Sending an event")]
    SendingEvent,
    #[message("Serving the websocket")]
    ServingWebsocket,
    #[message("Running a background task")]
    BackgroundTask,

    // --- Sessions ---
    #[message("A region's share must be at most {0}")]
    LayoutShare(u16),
    #[message("A session needs a name")]
    MissingName,
    #[message("The depth must be between 1 and {0}")]
    Depth(u32),
    #[message("The offset must be between 1 and {0:#x}")]
    Offset(u32),
    #[message("The most paths must be between 1 and {0}")]
    Paths(u32),
    #[message("Sessions need a database")]
    MissingDatabase,
    #[message("No session {0}")]
    MissingSession(u64),
    #[message("The open session cannot be deleted")]
    DeletingOpenSession,
    #[message("Loading session {0}")]
    LoadingSession(u64),
    #[message("Loading the watches of session {0}")]
    LoadingWatches(u64),

    // --- Database ---
    #[message("LOCALAPPDATA is not set")]
    MissingLocalAppData,
    #[message("neither XDG_DATA_HOME nor HOME is set")]
    MissingHome,
    #[message("Creating database directory {0}")]
    CreatingDatabaseDirectory(PathBuf),
    #[message("Opening database {0}")]
    OpeningDatabase(PathBuf),
    #[message("Opening connection pool for {0}")]
    OpeningPool(PathBuf),
    #[message("Migration file not found: {0}")]
    MissingMigration(String),
    #[message("Migration {0} is not valid UTF-8")]
    MigrationNotUtf8(String),
    #[message("Running migrations")]
    RunningMigrations,
    #[message("Encoding a setting")]
    EncodingSetting,
    #[message("Reading the configuration")]
    ReadingConfig,
    #[message("Reading configuration {0}")]
    ReadingConfigKey(ConfigKey),
    #[message("Decoding configuration {0}")]
    DecodingConfig(ConfigKey),
    #[message("Writing configuration {0}")]
    WritingConfig(ConfigKey),
    #[message("Removing configuration {0}")]
    RemovingConfig(ConfigKey),
    #[message("Listing sessions")]
    ListingSessions,
    #[message("Reading session {0}")]
    ReadingSession(u64),
    #[message("Creating a session")]
    CreatingSession,
    #[message("Inserting a session returned no id")]
    MissingSessionId,
    #[message("Updating session {0}")]
    UpdatingSession(u64),
    #[message("Opening session {0}")]
    OpeningSession(u64),
    #[message("Deleting session {0}")]
    DeletingSession(u64),
    #[message("Reading the watches of session {0}")]
    ReadingWatches(u64),
    #[message("Creating a watch")]
    CreatingWatch,
    #[message("Inserting a watch returned no id")]
    MissingWatchId,
    #[message("Importing watches")]
    ImportingWatches,
    #[message("Updating watches")]
    UpdatingWatches,
    #[message("Deleting watches")]
    DeletingWatches,
    #[message("Id {0} is out of range")]
    IdOutOfRange(u64),
    #[message("Stored id {0} is out of range")]
    StoredIdOutOfRange(i64),
}

/// The causes an [`Error`] wraps.
#[derive(Debug, because::Source)]
pub(crate) enum Source {
    Error(Error),
    Core(ptscan_core::Error),
    Block(ptscan_core::BlockError),
    Io(io::Error),
    TryFromInt(TryFromIntError),
    FromUtf8(FromUtf8Error),
    Sqll(sqll::Error),
    Pool(sqll::PoolError),
    Json(musli::json::Error),
    Websocket(musli_web::ws::Error),
    Join(tokio::task::JoinError),
}

/// Run `f` on tokio's blocking pool.
pub(crate) async fn blocking<T>(f: impl FnOnce() -> T + Send + 'static) -> Result<T>
where
    T: Send + 'static,
{
    tokio::task::spawn_blocking(f)
        .await
        .context(Message::BackgroundTask)
}
