use gloo_timers::future::TimeoutFuture;
use wasm_bindgen_futures::{JsFuture, spawn_local};
use yew::prelude::*;

use sockel::{Cluster, Gap, Stack};

use crate::{GITHUB, class};

const INSTALL: &str = "curl -fsSL https://udoprog.github.io/ptscan/install.sh | sh";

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

#[function_component]
pub fn Home() -> Html {
    html! {
        <div class={class::PROSE}>
            <h1>{ "ptscan" }</h1>
            <p class={class::LEAD}>
                { "ptscan finds, watches, and edits values in a running program's memory on Windows \
                   and Linux, similar to Cheat Engine. It runs as a local server and opens a web \
                   interface in your browser." }
            </p>

            <section>
                <h2>{ "How it works" }</h2>
                <p>
                    { "A running program keeps its numbers, text, and raw bytes in memory. Attach \
                       ptscan to a process and scan for a value you see in the program. As that value \
                       changes, scan again to narrow the matches down until only the address you want \
                       remains, then watch it or write a new value to it." }
                </p>
                <p>
                    { "Scans support integers, floating-point numbers, pointers, text in standard \
                       encodings, and byte arrays. When matching a single value is not enough, a small \
                       expression language lets you filter results with comparisons, arithmetic, \
                       following pointers, and regular expressions." }
                </p>
                <p>
                    { "Programs often place data at different memory addresses each time they start, \
                       so a raw address can stop working after a restart. A pointer scan finds a \
                       pointer path: a chain of references starting from a fixed part of the program \
                       (a loaded module) that still leads back to your value across runs." }
                </p>
            </section>

            <section id="install" class={class::ANCHOR}>
                <h2>{ "Install" }</h2>
                <Stack gap={Gap::Loose} flush=true>
                    <Command text={INSTALL} />
                    <p>
                        { "On Linux (" }<code>{ "x86_64" }</code>{ "), this installs " }
                        <code>{ "ptscan" }</code>{ " into " }<code>{ "~/.local/bin" }</code>
                        { " (set " }<code>{ "PTSCAN_INSTALL_DIR" }</code>
                        { " to choose another directory). Reading another process's memory on Linux \
                           requires ptrace permission; see the " }
                        <a href={format!("{GITHUB}#linux")}>{ "Linux setup notes" }</a>{ "." }
                    </p>
                    <p>
                        { "On Windows, download the zip archive from the " }
                        <a href={format!("{GITHUB}/releases")}>{ "releases page" }</a>{ "." }
                    </p>
                    <p>
                        { "Run " }<code>{ "ptscan" }</code>
                        { " to start the local server and open the web interface, or " }
                        <code>{ "ptscan update" }</code>{ " to upgrade to the latest release." }
                    </p>
                </Stack>
            </section>

            <section>
                <h2>{ "Links" }</h2>
                <Cluster gap={Gap::Loose}>
                    <a href={GITHUB}>{ "Repository" }</a>
                    <a href={format!("{GITHUB}#readme")}>{ "README" }</a>
                    <a href="https://docs.rs/ptscan">{ "Documentation" }</a>
                    <a href={format!("{GITHUB}/releases")}>{ "Releases" }</a>
                </Cluster>
            </section>
        </div>
    }
}
