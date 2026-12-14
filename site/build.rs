fn main() -> Result<(), trug_include::Error> {
    trug_include::include("manual.rs", b"")?;
    Ok(())
}
