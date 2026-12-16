//! Scan generations of the attached process, with undo and redo.

use std::sync::atomic::AtomicBool;
use std::sync::{Arc, RwLock};
use std::time::Instant;

use ptscan_core::{
    Address, BitSet, FilterExpr, InitialScanConfig, PortablePointer, Process, ProcessHandle,
    Proxy as _, ScanContext, ScanResults, Size, Token, Type, TypeHint, Value, ValueExpr,
    ValueHolder, ValueRef,
};
use tokio::sync::watch;

use crate::error::{Context as _, Error, Message, Result};
use crate::scratch::{parse_type, write_at};
use crate::{Shared, lock, read, write};

#[derive(Clone)]
struct Generation {
    results: ScanResults,
    value: ValueExpr,
}

impl Generation {
    fn bytes(&self) -> usize {
        self.results.bytes()
    }
}

/// A result on a page, whose current value is that of the value expression.
struct Row {
    address: Address,
    value_type: Type,
    initial: Value,
    last: Value,
    current: Value,
}

impl ValueHolder for Row {
    type Pointer = Address;

    fn pointer(&self) -> &Address {
        &self.address
    }

    fn value_type(&self) -> Type {
        self.value_type
    }

    fn initial(&self) -> ValueRef<'_> {
        self.initial.as_ref()
    }

    fn last(&self) -> ValueRef<'_> {
        self.last.as_ref()
    }

    fn insert(&mut self, value: Value) {
        self.current = value;
    }
}

struct Plan {
    filter: FilterExpr,
    value: ValueExpr,
    config: InitialScanConfig,
    suspend: bool,
}

#[derive(Default)]
pub(crate) struct Generations {
    scans: Vec<Arc<Generation>>,
    undone: Vec<Arc<Generation>>,
    running: Option<Arc<AtomicBool>>,
    last: Option<api::ScanOutcome>,
    /// Results of the current generation while it is taken out to be rescanned
    /// in place.
    in_place: Option<u64>,
    /// Bumped whenever the generations are discarded, so that a scan started
    /// before that does not add its result.
    epoch: u64,
}

impl Generations {
    fn state(&self) -> api::ScanState {
        api::ScanState {
            generations: (self.scans.len() + usize::from(self.in_place.is_some())) as u32,
            undone: self.undone.len() as u32,
            results: self
                .in_place
                .or_else(|| self.scans.last().map(|g| g.results.len() as u64))
                .unwrap_or(0),
            running: self.running.is_some(),
            last: self.last.clone(),
        }
    }

    fn cancel(&self) {
        if let Some(token) = &self.running {
            Token::from_raw(token).set();
        }
    }

    pub(crate) fn reset(&mut self) {
        self.cancel();
        self.running = None;
        self.in_place = None;
        self.scans.clear();
        self.undone.clear();
        self.last = None;
        self.epoch += 1;
    }
}

struct Progress(watch::Sender<api::ScanProgress>);

impl ptscan_core::ScanProgress for Progress {
    fn report_bytes(&mut self, _: Size) -> Result<(), ptscan_core::Error> {
        Ok(())
    }

    fn report(&mut self, percentage: usize, results: u64) -> Result<(), ptscan_core::Error> {
        self.0.send_replace(api::ScanProgress {
            percentage: percentage as u32,
            results,
        });
        Ok(())
    }
}

struct NoProgress;

impl ptscan_core::ScanProgress for NoProgress {
    fn report_bytes(&mut self, _: Size) -> Result<(), ptscan_core::Error> {
        Ok(())
    }

    fn report(&mut self, _: usize, _: u64) -> Result<(), ptscan_core::Error> {
        Ok(())
    }
}

impl Shared {
    pub fn scan_state(&self) -> api::ScanState {
        lock(&self.generations).state()
    }

    pub(crate) fn publish_scan_state(&self, generations: &Generations) -> api::ScanState {
        let state = generations.state();
        self.scan_state.send_replace(state.clone());
        state
    }

    /// Parse the request and start a scan in the background: an initial scan
    /// without generations, otherwise a rescan of the current one. A current
    /// generation larger than the copy limit is rescanned in place.
    pub fn start_scan(self: &Arc<Self>, request: api::ScanRequest) -> api::ScanResponse {
        let mut response = api::ScanResponse::default();

        let Some(handle) = lock(&self.handle).clone() else {
            response.error = Some("not attached to a process".into());
            return response;
        };

        let filter = if request.filter.trim().is_empty() {
            response.filter_error = Some("filter expression is empty".into());
            None
        } else {
            match FilterExpr::parse(&request.filter, &*read(&handle)) {
                Ok(filter) => Some(filter),
                Err(e) => {
                    response.filter_error = Some(format!("{e:#}"));
                    None
                }
            }
        };

        let value = if request.value.trim().is_empty() {
            Some(ValueExpr::Value)
        } else {
            match ValueExpr::parse(&request.value) {
                Ok(value) => Some(value),
                Err(e) => {
                    response.value_error = Some(format!("{e:#}"));
                    None
                }
            }
        };

        let (Some(filter), Some(value)) = (filter, value) else {
            return response;
        };

        let plan = Plan {
            filter,
            value,
            config: InitialScanConfig {
                alignment: request.alignment.map(|a| a as usize),
                modules_only: request.modules_only,
                ..Default::default()
            },
            suspend: request.suspend,
        };

        let mut generations = lock(&self.generations);

        if generations.running.is_some() {
            response.error = Some("a scan is already running".into());
            return response;
        }

        let token = Arc::new(AtomicBool::new(false));
        generations.running = Some(token.clone());
        let in_place = generations
            .scans
            .last()
            .is_some_and(|g| g.bytes() > self.rescan_copy_limit);

        let previous = if in_place {
            let previous = generations.scans.pop();
            generations.in_place = previous.as_ref().map(|g| g.results.len() as u64);
            previous
        } else {
            generations.scans.last().cloned()
        };

        let epoch = generations.epoch;
        self.progress.send_replace(api::ScanProgress::default());
        self.publish_scan_state(&generations);
        drop(generations);

        let shared = self.clone();

        std::thread::spawn(move || {
            let started = Instant::now();
            let token_ref = Token::from_raw(&token);

            // Without other references this takes the generation, which is
            // the case when it is rescanned in place.
            let mut generation = previous.map(Arc::unwrap_or_clone);
            let result = shared.run_scan(&handle, plan, &mut generation, token_ref);

            let cancelled = token_ref.test();
            let mut generations = lock(&shared.generations);

            if generations.epoch != epoch {
                return;
            }

            generations.running = None;
            generations.in_place = None;

            let mut outcome = api::ScanOutcome {
                cancelled,
                in_place,
                duration_ms: started.elapsed().as_millis() as u64,
                ..Default::default()
            };

            if let Err(e) = result {
                outcome.error = Some(format!("{e:#}"));

                // A generation rescanned in place is the only copy left.
                if !in_place {
                    generation = None;
                }
            }

            if let Some(generation) = generation {
                outcome.results = generation.results.len() as u64;
                generations.scans.push(Arc::new(generation));
                generations.undone.clear();
            }

            generations.last = Some(outcome);
            shared.publish_scan_state(&generations);
        });

        response
    }

    /// Rescan `generation`, or store a new one from an initial scan in it. A
    /// cancelled scan leaves its partial results.
    fn run_scan(
        &self,
        handle: &RwLock<ProcessHandle>,
        plan: Plan,
        generation: &mut Option<Generation>,
        token: &Token,
    ) -> Result<()> {
        let Plan {
            filter,
            value,
            config,
            suspend,
        } = plan;

        let progress = Progress(self.progress.clone());

        if let Some(generation) = generation {
            generation.value = value;
            let handle = read(handle);

            return suspended(&handle.process, suspend, || {
                handle
                    .rescan_values(
                        ScanContext::new(&self.pool, Some(token), progress),
                        &mut generation.results,
                        &filter,
                    )
                    .context(Message::Rescanning)
            });
        }

        let value_type = {
            let handle = read(handle);

            let filter_type = filter
                .value_type_of(&*handle, TypeHint::NoHint)
                .context(Message::FilterType)?;
            let value_type = value
                .value_type_of(&*handle, TypeHint::NoHint)
                .context(Message::ValueType)?;

            // The filter comes first, so that a number in the value expression
            // cannot change what is searched for.
            filter_type
                .unwrap_or(value_type)
                .ok_or_else(|| Error::from(Message::UnknownValueType))?
        };

        refresh_modules(handle)?;
        let handle = read(handle);
        let mut results = ScanResults::empty(value_type).context(Message::PreparingResults)?;

        let result = suspended(&handle.process, suspend, || {
            handle
                .initial_scan_results(
                    ScanContext::new(&self.pool, Some(token), progress),
                    &filter,
                    &mut results,
                    config,
                )
                .context(Message::Scanning)
        });

        *generation = Some(Generation { results, value });

        result
    }

    pub fn cancel_scan(&self) -> api::ScanState {
        let generations = lock(&self.generations);
        generations.cancel();
        generations.state()
    }

    pub fn reset_scan(&self) -> api::ScanState {
        let mut generations = lock(&self.generations);
        generations.reset();
        self.publish_scan_state(&generations)
    }

    pub fn undo_scan(&self) -> api::ScanState {
        let mut generations = lock(&self.generations);

        if generations.running.is_none() && generations.scans.len() > 1 {
            let generation = generations.scans.pop().unwrap();
            generations.undone.push(generation);
            return self.publish_scan_state(&generations);
        }

        generations.state()
    }

    pub fn redo_scan(&self) -> api::ScanState {
        let mut generations = lock(&self.generations);

        if generations.running.is_none()
            && let Some(generation) = generations.undone.pop()
        {
            generations.scans.push(generation);
            return self.publish_scan_state(&generations);
        }

        generations.state()
    }

    /// Remove the results at `addresses` from the current generation in place,
    /// like the GTK frontend. Generations redone from before the removal would
    /// bring the removed results back, so the redo stack is discarded.
    pub fn remove_scan_results(&self, addresses: &[u64]) -> api::RemoveScanResultsResponse {
        let mut generations = lock(&self.generations);
        let mut response = api::RemoveScanResultsResponse::default();

        if generations.running.is_some() {
            response.error = Some("a scan is running".into());
            response.state = generations.state();
            return response;
        }

        let mut marked = BitSet::new();
        let mut removed = 0u64;

        if let Some(g) = generations.scans.last() {
            let mut sorted = addresses.to_vec();
            sorted.sort_unstable();
            sorted.dedup();

            for address in sorted {
                if let Some(index) = g.results.index_of(Address::new(address)) {
                    marked.set(index);
                    removed = removed.saturating_add(1);
                }
            }
        }

        let Some(generation) = generations.scans.last_mut().filter(|_| removed > 0) else {
            response.state = generations.state();
            return response;
        };

        if let Err(e) = Arc::make_mut(generation).results.remove_marked(&marked) {
            response.error = Some(format!("{e:#}"));
            response.state = generations.state();
            return response;
        }

        generations.undone.clear();
        response.removed = removed;
        response.state = self.publish_scan_state(&generations);
        response
    }

    /// Parse `value` as `value_type` and write it at a result's address.
    pub fn write_scan_value(
        &self,
        request: api::WriteScanValueRequest,
    ) -> api::WriteScanValueResponse {
        let mut response = api::WriteScanValueResponse::default();

        let value_type = match parse_type(&request.value_type) {
            Ok(value_type) => value_type,
            Err(e) => {
                response.value_type_error = Some(e);
                return response;
            }
        };

        let value = match value_type.parse(request.value.trim()) {
            Ok(value) => value,
            Err(e) => {
                response.value_error = Some(e.to_string());
                return response;
            }
        };

        let Some(handle) = lock(&self.handle).clone() else {
            response.error = Some("not attached to a process".into());
            return response;
        };

        let handle = read(&handle);
        let address = Address::from(request.address);

        if let Err(e) = write_at(&handle, address, &value) {
            response.error = Some(format!("{e:#}"));
        }

        if let Ok((value, _)) = handle.address_proxy(&address).eval(value_type)
            && !matches!(value, Value::None)
        {
            response.current = Some(value.to_string());
        }

        response
    }

    /// Read a page of the current generation along with the values in memory
    /// now.
    pub fn scan_results(&self, offset: u64, limit: u32) -> Result<api::ScanResultsResponse> {
        let generation = {
            let generations = lock(&self.generations);

            if let Some(total) = generations.in_place {
                return Ok(api::ScanResultsResponse {
                    total,
                    offset,
                    error: Some("the current generation is being rescanned".into()),
                    ..Default::default()
                });
            }

            generations.scans.last().cloned()
        };
        let handle = lock(&self.handle).clone();

        let (Some(generation), Some(handle)) = (generation, handle) else {
            return Ok(api::ScanResultsResponse {
                offset,
                ..Default::default()
            });
        };

        let total = generation.results.len();
        let start = usize::try_from(offset).unwrap_or(usize::MAX).min(total);
        let end = start
            .saturating_add(limit.min(api::MAX_SCAN_PAGE) as usize)
            .min(total);

        let handle = read(&handle);
        let last_type = generation.results.last().ty();

        let page = generation
            .results
            .addresses()
            .iter_from(start)
            .take(end.saturating_sub(start));

        let mut rows = (start..end)
            .zip(page)
            .map_while(|(index, address)| {
                let last = generation.results.last().get(index)?;

                Some(Row {
                    address,
                    value_type: last_type,
                    initial: generation.results.initial().get(index)?,
                    current: last.clone(),
                    last,
                })
            })
            .collect::<Vec<_>>();

        let error = handle
            .refresh_dynamic_values(
                ScanContext::new(&self.pool, None, NoProgress),
                &mut rows,
                &generation.value,
            )
            .err()
            .map(|e| value_error_message(&generation.value, &e));

        // Some rows may have been evaluated before the failure, and the rest
        // still hold their last value.
        if error.is_some() {
            for row in &mut rows {
                row.current = Value::None;
            }
        }

        // What writing to a result replaces, which `current` is not if there is
        // a value expression.
        let has_expression = !generation.value.is_default();

        let results = rows
            .into_iter()
            .map(|row| {
                let value = has_expression.then(|| {
                    handle
                        .address_proxy(&row.address)
                        .eval(row.value_type)
                        .map_or(Value::None, |(value, _)| value)
                        .to_string()
                });

                let pointer = PortablePointer::from(handle.address_to_portable_base(row.address));

                api::ScanResult {
                    address: row.address.into(),
                    pointer: pointer.to_string(),
                    value_type: row.value_type.to_string(),
                    last: row.last.to_string(),
                    current: row.current.to_string(),
                    value,
                }
            })
            .collect();

        Ok(api::ScanResultsResponse {
            total: total as u64,
            offset: start as u64,
            results,
            error,
        })
    }
}

/// Why the value expression could not be evaluated for the results.
fn value_error_message(expr: &ValueExpr, error: &ptscan_core::Error) -> String {
    if error.is_type_inference() {
        format!(
            "Value `{expr}` failed: its type is unknown, name one with `as`, such as `*value as u32`"
        )
    } else {
        format!("Value `{expr}` failed: {error:#}")
    }
}

pub(crate) fn refresh_modules(handle: &RwLock<ProcessHandle>) -> Result<()> {
    let (modules, threads) = {
        let handle = read(handle);
        let modules = handle.get_modules().context(Message::LoadingModules)?;
        // Threads only name stack-relative results, so a platform without
        // thread listing scans without them.
        let threads = match handle.get_threads_with_modules(&modules) {
            Err(e) if e.is_unsupported() => Vec::new(),
            result => result.context(Message::LoadingThreads)?,
        };
        (modules, threads)
    };

    let mut handle = write(handle);
    handle.update_modules(modules);
    handle.update_threads(threads);
    Ok(())
}

/// Run `f` with the process suspended if `suspend` is set.
fn suspended<T>(process: &Process, suspend: bool, f: impl FnOnce() -> Result<T>) -> Result<T> {
    struct Resume<'a>(&'a Process);

    impl Drop for Resume<'_> {
        fn drop(&mut self) {
            _ = self.0.resume();
        }
    }

    if !suspend {
        return f();
    }

    process.suspend().context(Message::SuspendingProcess)?;
    let guard = Resume(process);
    let result = f();
    std::mem::forget(guard);
    let resumed = process.resume().context(Message::ResumingProcess);
    let value = result?;
    resumed?;
    Ok(value)
}
