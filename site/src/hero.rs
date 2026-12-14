//! The landing page's main graphic: a scanning head that goes over squares of memory.
//!
//! [`Memory`] is the model, which knows nothing of the page, and [`Stage`] draws it on every
//! frame while it can be seen.

use std::cell::{Cell, RefCell};
use std::f64::consts::PI;
use std::rc::{Rc, Weak};

use wasm_bindgen::JsCast;
use wasm_bindgen::closure::Closure;
use web_sys::{Element, IntersectionObserver, IntersectionObserverEntry, MediaQueryList, Window};
use yew::prelude::*;

use crate::class;

const COLS: usize = 8;
/// Even, for the head's round to end beside where it began.
const ROWS: usize = 6;
const COUNT: usize = COLS * ROWS;

/// Between the middles of two squares.
const PITCH: f64 = 64.0;
const SIZE: f64 = 50.0;
const CORNER: f64 = 11.0;
/// The head's radius.
const RING: f64 = 58.0;
const MARGIN: f64 = 32.0;
const WIDTH: f64 = COLS as f64 * PITCH + 2.0 * MARGIN;
const HEIGHT: f64 = ROWS as f64 * PITCH + 2.0 * MARGIN;

/// Squares the head passes in a second.
const SPEED: f64 = 4.0;
/// Where on its round the head starts: over the hit, near the middle.
const START: f64 = 17.5;
/// Degrees that the head's sweep turns in a second.
const TURN: f64 = 150.0;
/// Seconds it takes two squares to trade places.
const TRADE: f64 = 0.7;
/// The same when one of them is the hit, which is to be easy to follow.
const TRADE_HIT: f64 = 1.3;
/// Seconds between the attempts to find two squares that can.
const TRADE_EVERY: f64 = 0.025;
/// Seconds for a square's light to fall to about a third.
const FADE: f64 = 0.75;
/// Seconds the ring lasts that leaves the hit when the head finds it.
const PING: f64 = 1.3;
/// The longest step, for the time that no frames were drawn.
const MAX_STEP: f64 = 0.05;

#[derive(Clone, Copy, Debug, Default, PartialEq)]
struct Point {
    x: f64,
    y: f64,
}

impl Point {
    fn distance(self, other: Self) -> f64 {
        (self.x - other.x).hypot(self.y - other.y)
    }
}

/// The middle of a slot, counted row by row.
fn slot_at(slot: usize) -> Point {
    Point {
        x: MARGIN + ((slot % COLS) as f64 + 0.5) * PITCH,
        y: MARGIN + ((slot / COLS) as f64 + 0.5) * PITCH,
    }
}

/// The slot that the head comes to at `step` of its round: back and forth over the rows, and up
/// again along the first column, so that each slot is passed once and the end meets the start.
fn round(step: usize) -> usize {
    let step = step % COUNT;
    let lane = COLS - 1;

    match (step / lane, step % lane) {
        (row, along) if row < ROWS && row % 2 == 0 => row * COLS + 1 + along,
        (row, along) if row < ROWS => row * COLS + lane - along,
        _ => COUNT.saturating_sub(step + 1) * COLS,
    }
}

/// Where the head is after `travel` squares: a quadratic B-spline through its round, which rounds
/// the corners.
fn head_at(travel: f64) -> Point {
    let travel = travel.rem_euclid(COUNT as f64);
    let step = travel as usize;
    let t = travel.fract();

    let [a, b, c] = [step + COUNT - 1, step, step + 1].map(|step| slot_at(round(step)));
    let [p, q, r] = [(1.0 - t).powi(2) / 2.0, 0.5 + t - t * t, t * t / 2.0];

    Point {
        x: p * a.x + q * b.x + r * c.x,
        y: p * a.y + q * b.y + r * c.y,
    }
}

/// A square on its way between two slots.
#[derive(Clone, Copy, Debug)]
struct Trade {
    from: Point,
    to: Point,
    /// From 0 to 1.
    done: f64,
    /// How many seconds it takes.
    time: f64,
}

#[derive(Clone, Copy, Debug)]
struct Square {
    at: Point,
    scale: f64,
    /// How lit it is, from 0 to 1.
    light: f64,
    trade: Option<Trade>,
}

impl Square {
    /// Goes on with its trade. The two of a pair shrink and keep to opposite sides, so they pass
    /// without touching each other or the squares around them.
    fn advance(&mut self, dt: f64) {
        let Some(mut trade) = self.trade.take() else {
            return;
        };

        trade.done += dt / trade.time;

        if trade.done >= 1.0 {
            self.at = trade.to;
            self.scale = 1.0;
            return;
        }

        let eased = (1.0 - (PI * trade.done).cos()) / 2.0;
        let aside = (PI * eased).sin().max(0.0).powf(0.6);
        let (dx, dy) = (trade.to.x - trade.from.x, trade.to.y - trade.from.y);

        self.at = Point {
            x: trade.from.x + dx * eased - dy * aside * 0.31,
            y: trade.from.y + dy * eased + dx * aside * 0.31,
        };
        self.scale = 1.0 - 0.34 * aside;
        self.trade = Some(trade);
    }
}

#[derive(Clone, Debug)]
struct Memory {
    squares: Vec<Square>,
    /// The square in, or on its way to, each slot.
    slots: Vec<usize>,
    /// The square that holds what is looked for.
    hit: usize,
    travel: f64,
    head: Point,
    sweep: f64,
    /// From 0 to 1, while the hit's ring grows.
    ping: Option<f64>,
    /// The head is over the hit.
    found: bool,
    next_trade: f64,
    random: u32,
}

impl Memory {
    /// As the still picture shows it: the head over the hit, with a trail of light behind it.
    fn new() -> Self {
        let mut memory = Self {
            squares: (0..COUNT)
                .map(|slot| Square {
                    at: slot_at(slot),
                    scale: 1.0,
                    light: 0.0,
                    trade: None,
                })
                .collect(),
            slots: (0..COUNT).collect(),
            hit: round(START as usize),
            travel: 0.0,
            head: Point::default(),
            sweep: 0.0,
            ping: None,
            found: true,
            next_trade: f64::INFINITY,
            random: 0x2545_f491,
        };

        let steps = 120;

        for step in (0..=steps).rev() {
            memory.travel = START - SPEED * f64::from(step) / 60.0;
            memory.scan(1.0 / 60.0);
        }

        memory.ping = Some(0.45);
        memory.sweep = 0.0;
        memory.next_trade = TRADE_EVERY;
        memory
    }

    fn advance(&mut self, dt: f64) {
        self.travel = (self.travel + SPEED * dt).rem_euclid(COUNT as f64);
        self.sweep = (self.sweep + TURN * dt).rem_euclid(360.0);

        for square in &mut self.squares {
            square.advance(dt);
        }

        self.next_trade -= dt;

        if self.next_trade <= 0.0 {
            self.next_trade = TRADE_EVERY;
            self.trade();
        }

        self.ping = self
            .ping
            .map(|ping| ping + dt / PING)
            .filter(|ping| *ping < 1.0);

        self.scan(dt);
    }

    /// Lights what is under the head, and fades the rest.
    fn scan(&mut self, dt: f64) {
        self.head = head_at(self.travel);
        let fade = (-dt / FADE).exp();

        for square in &mut self.squares {
            let under = (1.4 - square.at.distance(self.head) / (PITCH * 0.75)).clamp(0.0, 1.0);
            square.light = (square.light * fade).max(under);
        }

        let Some(hit) = self.squares.get(self.hit) else {
            return;
        };

        let found = hit.at.distance(self.head) < PITCH * 0.5;

        if found && !self.found {
            self.ping = Some(0.0);
        }

        self.found = found;
    }

    /// Has two neighbours trade places, unless others do beside the ones picked, which they would
    /// run into, or the head comes by before they are done.
    fn trade(&mut self) {
        let a = self.pick(COUNT);

        let b = if self.pick(2) == 0 {
            a + COLS
        } else if a % COLS + 1 < COLS {
            a + 1
        } else {
            return;
        };

        let (Some(&first), Some(&second)) = (self.slots.get(a), self.slots.get(b)) else {
            return;
        };

        let within = |at: Point, reach: f64| {
            at.distance(slot_at(a)).min(at.distance(slot_at(b))) <= reach * PITCH
        };

        if self
            .squares
            .iter()
            .filter_map(|square| square.trade)
            .any(|trade| within(trade.from, 1.0) || within(trade.to, 1.0))
        {
            return;
        }

        let time = if [first, second].contains(&self.hit) {
            TRADE_HIT
        } else {
            TRADE
        };

        // In steps of half a square, and one more for what is left of the last.
        let passed = (0..=(SPEED * time * 2.0) as u32 + 1)
            .any(|half| within(head_at(self.travel + f64::from(half) / 2.0), 1.5));

        if passed {
            return;
        }

        for (square, from, to) in [(first, a, b), (second, b, a)] {
            if let Some(square) = self.squares.get_mut(square) {
                square.trade = Some(Trade {
                    from: slot_at(from),
                    to: slot_at(to),
                    done: 0.0,
                    time,
                });
            }
        }

        self.slots.swap(a, b);
    }

    /// A number below `limit`, from xorshift: the order only has to look random.
    fn pick(&mut self, limit: usize) -> usize {
        self.random ^= self.random << 13;
        self.random ^= self.random >> 17;
        self.random ^= self.random << 5;
        (self.random >> 8) as usize % limit.max(1)
    }
}

fn place(square: &Square) -> String {
    let Point { x, y } = square.at;
    format!("translate({x:.1} {y:.1}) scale({:.3})", square.scale)
}

fn light(square: &Square) -> String {
    format!("{:.2}", square.light)
}

fn head(memory: &Memory) -> String {
    format!("translate({:.1} {:.1})", memory.head.x, memory.head.y)
}

fn sweep(memory: &Memory) -> String {
    format!("rotate({:.1})", memory.sweep)
}

/// Where the hit's ring is and how large, and how much of it can be seen.
fn ping(memory: &Memory) -> (String, String) {
    let at = memory.squares.get(memory.hit).map(|square| square.at);

    let (Some(Point { x, y }), Some(ping)) = (at, memory.ping) else {
        return (String::from("scale(0)"), String::from("0"));
    };

    let scale = 1.0 + 2.2 * (1.0 - (1.0 - ping).powi(3));

    (
        format!("translate({x:.1} {y:.1}) scale({scale:.3})"),
        format!("{:.2}", 1.0 - ping),
    )
}

/// The parts of the drawing that move.
#[derive(Clone, Default, PartialEq)]
struct Parts {
    root: NodeRef,
    squares: Vec<(NodeRef, NodeRef)>,
    head: NodeRef,
    sweep: NodeRef,
    ping: NodeRef,
}

impl Parts {
    fn new() -> Self {
        Self {
            squares: (0..COUNT).map(|_| Default::default()).collect(),
            ..Self::default()
        }
    }
}

/// An attribute of an element, written only when it changes.
struct Attribute {
    element: Option<Element>,
    name: &'static str,
    value: String,
}

impl Attribute {
    fn new(node: &NodeRef, name: &'static str) -> Self {
        Self {
            element: node.cast(),
            name,
            value: String::new(),
        }
    }

    fn set(&mut self, value: String) {
        if self.value == value {
            return;
        }

        if let Some(element) = &self.element {
            let _ = element.set_attribute(self.name, &value);
        }

        self.value = value;
    }
}

struct Scene {
    memory: Memory,
    squares: Vec<(Attribute, Attribute)>,
    head: Attribute,
    sweep: Attribute,
    ping: (Attribute, Attribute),
    /// When the last frame was drawn, in milliseconds.
    last: Option<f64>,
}

impl Scene {
    fn new(parts: &Parts) -> Self {
        Self {
            memory: Memory::new(),
            squares: parts
                .squares
                .iter()
                .map(|(square, light)| {
                    (
                        Attribute::new(square, "transform"),
                        Attribute::new(light, "opacity"),
                    )
                })
                .collect(),
            head: Attribute::new(&parts.head, "transform"),
            sweep: Attribute::new(&parts.sweep, "transform"),
            ping: (
                Attribute::new(&parts.ping, "transform"),
                Attribute::new(&parts.ping, "opacity"),
            ),
            last: None,
        }
    }

    fn frame(&mut self, now: f64) {
        let elapsed = self.last.map_or(0.0, |last| (now - last) / 1000.0);
        self.last = Some(now);
        self.memory.advance(elapsed.clamp(0.0, MAX_STEP));

        for (square, (at, lit)) in self.memory.squares.iter().zip(&mut self.squares) {
            at.set(place(square));
            lit.set(light(square));
        }

        let (ring, seen) = ping(&self.memory);
        self.head.set(head(&self.memory));
        self.sweep.set(sweep(&self.memory));
        self.ping.0.set(ring);
        self.ping.1.set(seen);
    }
}

/// Draws the scene, frame by frame, for as long as there is anybody to see it move.
struct Stage {
    window: Window,
    scene: RefCell<Scene>,
    request: Cell<Option<i32>>,
    on_screen: Cell<bool>,
    paused: Cell<bool>,
    reduced: Option<MediaQueryList>,
    observer: Option<IntersectionObserver>,
    on_frame: Closure<dyn Fn(f64)>,
    on_reduced: Closure<dyn Fn()>,
    _on_screen: Closure<dyn Fn(Vec<IntersectionObserverEntry>)>,
}

impl Stage {
    fn new(window: Window, parts: &Parts) -> Rc<Self> {
        let stage = Rc::new_cyclic(|stage: &Weak<Self>| {
            let on_frame = {
                let stage = stage.clone();

                Closure::<dyn Fn(f64)>::new(move |now| {
                    if let Some(stage) = stage.upgrade() {
                        stage.frame(now);
                    }
                })
            };

            let on_reduced = {
                let stage = stage.clone();

                Closure::<dyn Fn()>::new(move || {
                    if let Some(stage) = stage.upgrade() {
                        stage.update();
                    }
                })
            };

            let on_screen = {
                let stage = stage.clone();

                Closure::<dyn Fn(Vec<IntersectionObserverEntry>)>::new(
                    move |entries: Vec<IntersectionObserverEntry>| {
                        let (Some(stage), Some(entry)) = (stage.upgrade(), entries.last()) else {
                            return;
                        };

                        stage.on_screen.set(entry.is_intersecting());
                        stage.update();
                    },
                )
            };

            let reduced = window
                .match_media("(prefers-reduced-motion: reduce)")
                .ok()
                .flatten();

            let observer = IntersectionObserver::new(on_screen.as_ref().unchecked_ref()).ok();

            Self {
                window,
                scene: RefCell::new(Scene::new(parts)),
                request: Cell::new(None),
                on_screen: Cell::new(false),
                paused: Cell::new(false),
                reduced,
                observer,
                on_frame,
                on_reduced,
                _on_screen: on_screen,
            }
        });

        if let Some(reduced) = &stage.reduced {
            let _ = reduced.add_event_listener_with_callback(
                "change",
                stage.on_reduced.as_ref().unchecked_ref(),
            );
        }

        if let (Some(observer), Some(root)) = (&stage.observer, parts.root.cast::<Element>()) {
            observer.observe(&root);
        }

        stage
    }

    fn pause(&self, paused: bool) {
        self.paused.set(paused);
        self.update();
    }

    /// Starts or stops asking for frames. The browser gives none to a page that is hidden.
    fn update(&self) {
        let reduced = self.reduced.as_ref().is_some_and(MediaQueryList::matches);

        if self.on_screen.get() && !self.paused.get() && !reduced {
            self.request();
        } else {
            self.cancel();
        }
    }

    fn request(&self) {
        if self.request.get().is_some() {
            return;
        }

        let callback = self.on_frame.as_ref().unchecked_ref();
        self.request
            .set(self.window.request_animation_frame(callback).ok());
    }

    fn cancel(&self) {
        if let Some(request) = self.request.take() {
            let _ = self.window.cancel_animation_frame(request);
        }

        if let Ok(mut scene) = self.scene.try_borrow_mut() {
            scene.last = None;
        }
    }

    fn frame(&self, now: f64) {
        self.request.set(None);

        if let Ok(mut scene) = self.scene.try_borrow_mut() {
            scene.frame(now);
        }

        self.request();
    }
}

impl Drop for Stage {
    fn drop(&mut self) {
        self.cancel();

        if let Some(observer) = &self.observer {
            observer.disconnect();
        }

        if let Some(reduced) = &self.reduced {
            let _ = reduced.remove_event_listener_with_callback(
                "change",
                self.on_reduced.as_ref().unchecked_ref(),
            );
        }
    }
}

fn square(index: usize, square: &Square, hit: bool, nodes: &(NodeRef, NodeRef)) -> Html {
    let (node, lit) = nodes;
    let half = format!("{}", -SIZE / 2.0);
    let size = format!("{SIZE}");
    let corner = format!("{CORNER}");

    // Not all memory is alike: a few tones, spread without a visible pattern.
    let tone = ["0.12", "0.2", "0.15", "0.26", "0.17"]
        .get(index * 7 % 11 % 5)
        .copied();

    html! {
        <g ref={node} transform={place(square)}>
            <rect x={half.clone()} y={half.clone()} width={size.clone()} height={size.clone()}
                rx={corner.clone()} class={class::SCAN_SQUARE} opacity={tone} />
            if hit {
                <rect x={half.clone()} y={half} width={size.clone()} height={size} rx={corner.clone()}
                    class={class::SCAN_HIT} />
            } else {
                <rect ref={lit} x={half.clone()} y={half} width={size.clone()} height={size}
                    rx={corner.clone()} class={class::SCAN_LIT} opacity={light(square)} />
            }
        </g>
    }
}

/// Memory being scanned, and a button that stops it.
#[function_component]
pub fn Hero() -> Html {
    let parts = use_memo((), |()| Parts::new());
    let memory = use_memo((), |()| Memory::new());
    let stage = use_mut_ref(|| None::<Rc<Stage>>);
    let paused = use_state(|| false);

    {
        let parts = parts.clone();
        let stage = stage.clone();

        use_effect_with((), move |()| {
            if let Ok(mut stage) = stage.try_borrow_mut() {
                *stage = web_sys::window().map(|window| Stage::new(window, &parts));
            }

            move || {
                if let Ok(mut stage) = stage.try_borrow_mut() {
                    *stage = None;
                }
            }
        });
    }

    let onclick = {
        let paused = paused.clone();

        Callback::from(move |_: MouseEvent| {
            let pause = !*paused;

            if let Ok(stage) = stage.try_borrow()
                && let Some(stage) = &*stage
            {
                stage.pause(pause);
            }

            paused.set(pause);
        })
    };

    let squares = memory
        .squares
        .iter()
        .zip(&parts.squares)
        .enumerate()
        .map(|(index, (state, nodes))| square(index, state, index == memory.hit, nodes));

    let (ring, seen) = ping(&memory);

    html! {
        <div class={class::SCAN}>
            <svg ref={&parts.root} viewBox={format!("0 0 {WIDTH} {HEIGHT}")} aria-hidden="true">
                <linearGradient id="scan-ground" x1="0" y1="0" x2="1" y2="1">
                    <stop offset="0" class={class::SCAN_WARM} />
                    <stop offset="1" class={class::SCAN_HOT} />
                </linearGradient>
                <rect width="100%" height="100%" fill="url(#scan-ground)" />
                { for squares }
                <circle ref={&parts.ping} r="25" class={class::SCAN_PING} transform={ring}
                    opacity={seen} />
                <g ref={&parts.head} class={class::SCAN_HEAD} transform={head(&memory)}>
                    <circle r={RING.to_string()} class={class::SCAN_LENS} />
                    <g ref={&parts.sweep} transform={sweep(&memory)}>
                        <path d="M0 0-10.1-57.1A58 58 0 0 1 43.1-38.8Z" class={class::SCAN_SWEEP} />
                        <path d="M0 0 43.1-38.8" />
                    </g>
                    <circle r={RING.to_string()} />
                </g>
            </svg>
            <button type="button" class={class::SCAN_PAUSE} {onclick}
                aria-label={if *paused { "Play the animation" } else { "Pause the animation" }}>
                <svg viewBox="0 0 16 16" aria-hidden="true">
                    if *paused {
                        <path d="M5 3v10l8-5z" />
                    } else {
                        <path d="M4 3h3v10H4zM9 3h3v10H9z" />
                    }
                </svg>
            </button>
        </div>
    }
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeSet;

    use super::{CORNER, COUNT, MARGIN, Memory, PITCH, RING, SIZE, head_at, round, slot_at};

    #[test]
    fn the_round_passes_each_slot_once_and_closes() {
        let slots = (0..COUNT).map(round).collect::<BTreeSet<_>>();
        assert_eq!(slots, (0..COUNT).collect());

        for step in 0..COUNT {
            let (a, b) = (slot_at(round(step)), slot_at(round(step + 1)));
            assert_eq!(a.distance(b), PITCH, "step {step}");
        }
    }

    #[test]
    fn the_head_never_jumps() {
        let mut last = head_at(0.0);

        for step in 1..=COUNT * 20 {
            let next = head_at(step as f64 / 20.0);
            assert!(last.distance(next) < PITCH / 15.0, "step {step}");
            last = next;
        }

        assert_eq!(last, head_at(0.0));
    }

    #[test]
    fn the_still_picture_has_the_head_over_the_hit() {
        let memory = Memory::new();
        assert!(memory.squares[memory.hit].at.distance(memory.head) < 0.001);
        assert_eq!(memory.squares[memory.hit].light, 1.0);
    }

    #[test]
    fn squares_trade_places_clear_of_each_other_and_the_head() {
        let mut memory = Memory::new();
        let mut traded = BTreeSet::new();

        for _ in 0..60 * 60 {
            memory.advance(1.0 / 60.0);

            for (i, a) in memory.squares.iter().enumerate() {
                if a.trade.is_some() {
                    traded.insert(i);
                    assert!(a.at.distance(memory.head) > RING, "{a:?}");
                }

                assert!(a.at.x > MARGIN && a.at.y > MARGIN);

                for b in &memory.squares[..i] {
                    // Between the middles of their rounded corners.
                    let reach = (SIZE / 2.0 - CORNER) * (a.scale + b.scale);
                    let dx = ((a.at.x - b.at.x).abs() - reach).max(0.0);
                    let dy = ((a.at.y - b.at.y).abs() - reach).max(0.0);
                    let apart = dx.hypot(dy) - CORNER * (a.scale + b.scale);
                    assert!(apart >= 0.0, "{apart}: {a:?} {b:?}");
                }
            }
        }

        assert_eq!(traded.len(), COUNT);

        let slots = memory.slots.iter().copied().collect::<BTreeSet<_>>();
        assert_eq!(slots, (0..COUNT).collect());
    }
}
