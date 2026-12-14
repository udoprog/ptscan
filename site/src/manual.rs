use trug_manual::Manual;

/// The manual rendered from `manual/`, empty when built without trug.
pub fn get() -> &'static Manual {
    trug_manual::include!()
}
