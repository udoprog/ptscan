use gloo_timers::future::TimeoutFuture;
use wasm_bindgen_futures::{JsFuture, spawn_local};
use yew::prelude::*;

use sockel::{Button, ButtonVariant, Card, CardGrid, Cluster, Gap, GridSize, Justify, Stack};

use crate::hero::Hero;
use crate::{GITHUB, class};

const INSTALL: &str = "curl -fsSL https://udoprog.github.io/ptscan/install.sh | sh";

const PATH: &str = include_str!("../art/path.svg");

/// What a part of ptscan shows: the `Scan` part or the `Scratch` part.
struct Screen {
    title: &'static str,
    filter: Option<&'static str>,
    columns: &'static [&'static str],
    rows: &'static [&'static [&'static str]],
    status: &'static str,
}

struct Step {
    title: &'static str,
    about: &'static str,
    screen: Screen,
    chapter: (&'static str, &'static str),
}

/// The hunt of the manual's first chapter, with its results.
const HUNT: &[Step] = &[
    Step {
        title: "Scan for what you see",
        about: "The game says you have 1000 health. Ask for every place in its memory that holds 1000.",
        screen: Screen {
            title: "Scan",
            filter: Some("value == 1000"),
            columns: &["Pointer", "Type", "Last", "Current"],
            rows: &[
                &["0x7FC833E66388", "u32", "1000", "1000"],
                &["0x7FC833E663D0", "u32", "1000", "1000"],
                &["0x7FC833E7FAAC", "u32", "1000", "1000"],
            ],
            status: "Found 15 results in 1 ms",
        },
        chapter: ("first-scan#the-first-scan", "The first scan"),
    },
    Step {
        title: "Narrow it down",
        about: "Take a hit, and ask again with the new number. Only the places that followed along are left.",
        screen: Screen {
            title: "Scan",
            filter: Some("value == 963"),
            columns: &["Pointer", "Type", "Last", "Current"],
            rows: &[
                &["0x7FC833E66388", "u32", "963", "963"],
                &["0x7FC833E663D0", "u32", "963", "963"],
            ],
            status: "Found 2 results in 0 ms",
        },
        chapter: ("first-scan#narrowing-it-down", "Narrowing it down"),
    },
    Step {
        title: "Watch it change",
        about: "Put what you found on the scratch list. Its value is read again every second while you play on.",
        screen: Screen {
            title: "Scratch",
            filter: None,
            columns: &["Pointer", "Type", "Value"],
            rows: &[
                &["0x7FC833E66388", "u32", "963"],
                &["0x7FC833E663D0", "u32", "963"],
            ],
            status: "",
        },
        chapter: ("first-scan#keeping-it", "Keeping it"),
    },
    Step {
        title: "Write your own",
        about: "One of the two is only a copy. Write to them and see which one the game cares about: that is your health.",
        screen: Screen {
            title: "Scratch entry",
            filter: None,
            columns: &["Pointer", "Type", "Value"],
            rows: &[&["0x7FC833E663D0", "u32", "5000"]],
            status: "Now 5000",
        },
        chapter: ("first-scan#which-one-is-it", "Which one is it?"),
    },
];

/// The path of the manual's chapter about pointers, step by step.
const PATH_STEPS: &[(&str, &str)] = &[
    (
        "\"pointers\" + 0x3058",
        "Start in the program itself, where things keep their place. There is a pointer to the game.",
    ),
    (
        "-> 0x8",
        "Follow it, and go 8 bytes further. There is a pointer to the player.",
    ),
    (
        "-> 0x10",
        "Follow that one, and go 16 bytes further. There is the health.",
    ),
];

struct Strength {
    icon: &'static str,
    title: &'static str,
    about: &'static str,
    filter: Option<&'static str>,
    chapter: (&'static str, &'static str),
}

const STRENGTHS: &[Strength] = &[
    Strength {
        icon: include_str!("../art/moved.svg"),
        title: "You don't have to know the number",
        about: "Only a bar, and no number on it? Keep what went down, then what went up, until one is left.",
        filter: Some("value < last"),
        chapter: (
            "scanning#narrowing-without-a-number",
            "Narrowing without a number",
        ),
    },
    Strength {
        icon: include_str!("../art/beside.svg"),
        title: "Ask about the neighbours",
        about: "Not just any 1000, but the one with 250 gold right beside it. In the manual, that takes one scan.",
        filter: Some("value == 1000 and *(&value + 8) as f64 == 250"),
        chapter: ("filters#looking-next-door", "Looking next door"),
    },
    Strength {
        icon: include_str!("../art/kinds.svg"),
        title: "More than whole numbers",
        about: "Look for decimals, pointers, text and raw bytes too. Text can be matched with a regular expression.",
        filter: Some("value ~ \"Rince[a-z]+\""),
        chapter: ("filters#text", "Text"),
    },
    Strength {
        icon: include_str!("../art/undo.svg"),
        title: "Take back a wrong guess",
        about: "Did a scan remove too much? Undo it, and the matches you had are back. That makes it cheap to try things.",
        filter: None,
        chapter: ("scanning#when-you-went-too-far", "When you went too far"),
    },
    Strength {
        icon: include_str!("../art/session.svg"),
        title: "Go on where you left off",
        about: "Give each game a session of its own. It keeps your scratch list, your filter and the name of the program.",
        filter: None,
        chapter: ("sessions#sessions", "Sessions"),
    },
    Strength {
        icon: include_str!("../art/local.svg"),
        title: "It stays on your computer",
        about: "ptscan is a single program, and a page in your browser is its window. Nothing is sent over the internet.",
        filter: None,
        chapter: (
            "installing#starting-it-for-the-first-time",
            "Starting it for the first time",
        ),
    },
];

const CHAPTERS: &[(&str, &str, &str)] = &[
    (
        "first-scan",
        "Your first scan",
        "Find a number, watch it, and change it.",
    ),
    (
        "scanning",
        "Narrowing down",
        "From a million matches to one.",
    ),
    (
        "filters",
        "Filters",
        "Say precisely what you are looking for.",
    ),
    ("pointers", "Pointers", "Find it again after a restart."),
];

/// How long the copy button says what happened.
const COPIED_MS: u32 = 1500;

#[derive(Properties, PartialEq)]
struct CommandProps {
    text: AttrValue,
}

/// Writes `text` to the clipboard, `false` when the browser doesn't let it.
async fn copy(text: &str) -> bool {
    let Some(window) = web_sys::window() else {
        return false;
    };

    // Browsers have no clipboard outside of a secure context.
    if !window.is_secure_context() {
        return false;
    }

    let promise = window.navigator().clipboard().write_text(text);
    JsFuture::from(promise).await.is_ok()
}

/// A command to run, and a button that copies it.
#[function_component]
fn Command(props: &CommandProps) -> Html {
    let label = use_state(|| "Copy");

    let onclick = {
        let label = label.clone();
        let text = props.text.clone();

        Callback::from(move |_: MouseEvent| {
            let label = label.clone();
            let text = text.clone();

            spawn_local(async move {
                if copy(&text).await {
                    label.set("Copied");
                    TimeoutFuture::new(COPIED_MS).await;
                    label.set("Copy");
                } else {
                    label.set("Press Ctrl+C");
                }
            });
        })
    };

    html! {
        <div class={class::COMMAND}>
            <code class={class::COMMAND_TEXT}>{ props.text.clone() }</code>
            <button type="button" class={class::COMMAND_COPY} {onclick} aria-live="polite">
                { *label }
            </button>
        </div>
    }
}

/// A link to a chapter of the manual, or to a heading in one.
fn chapter((page, title): (&'static str, &'static str)) -> Html {
    html! { <a href={format!("#/manual/{page}")}>{ title }</a> }
}

fn art(svg: &'static str) -> Html {
    Html::from_html_unchecked(AttrValue::Static(svg))
}

fn screen(screen: &'static Screen) -> Html {
    html! {
        <div class={class::SCREEN}>
            <Cluster justify={Justify::Between}>
                <b>{ screen.title }</b>
                <span>{ screen.status }</span>
            </Cluster>
            if let Some(filter) = screen.filter {
                <code class={class::SCREEN_FILTER}>{ filter }</code>
            }
            <table class={class::READINGS}>
                <thead>
                    <tr>{ for screen.columns.iter().map(|name| html! { <th scope="col">{ *name }</th> }) }</tr>
                </thead>
                <tbody>
                    { for screen.rows.iter().map(|row| html! {
                        <tr>{ for row.iter().map(|cell| html! { <td>{ *cell }</td> }) }</tr>
                    }) }
                </tbody>
            </table>
        </div>
    }
}

#[function_component]
pub fn Home() -> Html {
    html! {
        <div class={class::LANDING}>
            <section class={classes!(class::SPLIT, class::MIDDLE)}>
                <Stack gap={Gap::Wide} flush=true>
                    <h1 class={class::DISPLAY}>
                        { "Find the value. Change it. Find it again tomorrow." }
                    </h1>
                    <p class={class::LEAD}>
                        { "Every number a program shows you is somewhere in its memory. ptscan finds \
                           out where, lets you watch it and write your own, and works out a path that \
                           still leads there after a restart." }
                    </p>
                    <Command text={INSTALL} />
                    <Cluster>
                        <Button variant={ButtonVariant::Primary} href="#hunt">{ "See how it works" }</Button>
                        <Button variant={ButtonVariant::Ghost} href="#/manual/">{ "Read the manual" }</Button>
                    </Cluster>
                    <p class={class::NOTE}>{ "For Linux and Windows. Free and open source." }</p>
                </Stack>
                <Hero />
            </section>

            <section id="hunt" class={class::ANCHOR}>
                <Stack gap={Gap::Wide} flush=true>
                    <h2 class={class::HEADING}>{ "From 15 places to the right one" }</h2>
                    <p class={class::LEAD}>
                        { "Take a game where you have 1000 health. This is how you find it, and what \
                           ptscan shows you on the way." }
                    </p>
                    <ol class={class::STEPS}>
                        { for HUNT.iter().map(|step| html! {
                            <Card tag="li" gap={Gap::Medium} class={class::STEP}>
                                <h3 class={class::TITLE}>{ step.title }</h3>
                                <p>{ step.about }</p>
                                { screen(&step.screen) }
                                <p>{ chapter(step.chapter) }</p>
                            </Card>
                        }) }
                    </ol>
                </Stack>
            </section>

            <section id="pointers" class={class::ANCHOR}>
                <Stack gap={Gap::Wide} flush=true>
                    <h2 class={class::HEADING}>{ "Restart the game, and still find it" }</h2>
                    <p class={class::LEAD}>
                        { "Programs get new memory each time they start, so an address is only good \
                           for today. A pointer scan finds paths that begin in the program itself and \
                           lead to your value. Keep those that still work after a restart." }
                    </p>
                    <div class={classes!(class::SPLIT, class::MIDDLE)}>
                        <div class={class::TINT}>{ art(PATH) }</div>
                        <Stack gap={Gap::Loose} flush=true>
                            <dl class={class::PATH}>
                                { for PATH_STEPS.iter().map(|(step, about)| html! {
                                    <div><dt><code>{ *step }</code></dt><dd>{ *about }</dd></div>
                                }) }
                            </dl>
                            <div class={class::SCREEN}>
                                <table class={class::READINGS}>
                                    <thead><tr>
                                        <th scope="col">{ "Pointer" }</th>
                                        <th scope="col">{ "Today" }</th>
                                        <th scope="col">{ "Restarted" }</th>
                                    </tr></thead>
                                    <tbody>
                                        <tr><td>{ "0xF4AD530" }</td><td>{ "1000" }</td><td>{ "?" }</td></tr>
                                        <tr>
                                            <td>{ "\"pointers\" + 0x3058 -> 0x8 -> 0x10" }</td>
                                            <td>{ "1000" }</td><td>{ "1000" }</td>
                                        </tr>
                                    </tbody>
                                </table>
                            </div>
                            <p>{ chapter(("pointers", "How pointers work, and how to scan for them")) }</p>
                        </Stack>
                    </div>
                </Stack>
            </section>

            <section>
                <Stack gap={Gap::Wide} flush=true>
                    <h2 class={class::HEADING}>{ "Made for the hard ones, too" }</h2>
                    <CardGrid size={GridSize::Wide}>
                        { for STRENGTHS.iter().map(|strength| html! {
                            <Stack tag="li" flush=true>
                                <span class={class::ICON}>{ art(strength.icon) }</span>
                                <h3 class={class::TITLE}>{ strength.title }</h3>
                                <p>{ strength.about }</p>
                                if let Some(filter) = strength.filter {
                                    <p><code class={class::FILTER}>{ filter }</code></p>
                                }
                                <p>{ chapter(strength.chapter) }</p>
                            </Stack>
                        }) }
                    </CardGrid>
                </Stack>
            </section>

            <section class={classes!(class::TINT, class::SPLIT)}>
                <Stack gap={Gap::Loose} flush=true>
                    <h2 class={class::HEADING}>{ "Never done this before? Start here." }</h2>
                    <p>
                        { "The manual is a course. It comes with small practice programs to try \
                           everything on, and introduces one idea at a time. In about ten minutes you \
                           have changed your first number." }
                    </p>
                    <Cluster>
                        <Button variant={ButtonVariant::Primary} href="#/manual/">{ "Read the manual" }</Button>
                    </Cluster>
                </Stack>
                <ul class={class::CHAPTERS}>
                    { for CHAPTERS.iter().map(|(page, title, about)| html! {
                        <li>{ chapter((page, title)) }<span>{ *about }</span></li>
                    }) }
                </ul>
            </section>

            <section id="install" class={class::ANCHOR}>
                <Stack gap={Gap::Wide} flush=true>
                    <h2 class={class::HEADING}>{ "Install" }</h2>
                    <div class={class::SPLIT}>
                        <Stack gap={Gap::Loose} flush=true>
                            <h3 class={class::TITLE}>{ "Linux" }</h3>
                            <Command text={INSTALL} />
                            <p>
                                { "This puts " }<code>{ "ptscan" }</code>{ " in " }
                                <code>{ "~/.local/bin" }</code>{ ", for " }<code>{ "x86_64" }</code>
                                { ". Type " }<code>{ "ptscan" }</code>{ " to start it." }
                            </p>
                            <p>
                                { "Many systems don't let one program look into another until you allow \
                                   it. " }
                                { chapter((
                                    "installing#permission-to-look-at-other-programs",
                                    "How to give ptscan permission",
                                )) }
                            </p>
                        </Stack>
                        <Stack gap={Gap::Loose} flush=true>
                            <h3 class={class::TITLE}>{ "Windows" }</h3>
                            <Cluster>
                                <Button variant={ButtonVariant::Primary}
                                    href={format!("{GITHUB}/releases/latest")}>
                                    { "Get the latest release" }
                                </Button>
                            </Cluster>
                            <p>
                                { "Download the file that ends in " }<code>{ "windows.zip" }</code>
                                { ", drag " }<code>{ "ptscan.exe" }</code>
                                { " out of it and double-click it. There is nothing else to install." }
                            </p>
                            <p>{ chapter(("installing#on-windows", "Installing on Windows")) }</p>
                        </Stack>
                    </div>
                    <p class={class::NOTE}>
                        { "Later, " }<code>{ "ptscan update" }</code>
                        { " gets you the newest release. Only use ptscan on programs of your own and on \
                           games you play by yourself." }
                    </p>
                </Stack>
            </section>
        </div>
    }
}
