//! Finds the Monkey C sources the benchmarks run on.
//!
//! Garmin's license doesn't allow the SDK samples to be committed, so they're read from an
//! installed SDK. `RAFIKI_BENCH_SOURCES` points the benchmarks at another directory.

use std::env;
use std::fs;
use std::io;
use std::path::{Path, PathBuf};

const SOURCES_VARIABLE: &str = "RAFIKI_BENCH_SOURCES";

/// Where the SDK manager keeps its state, relative to the home directory.
const SDK_MANAGER_DIRECTORIES: [&str; 2] = [
    "Library/Application Support/Garmin/ConnectIQ",
    ".Garmin/ConnectIQ",
];

/// The contents of every `.mc` file to benchmark, or `None` when there's no SDK to read from.
/// Files that aren't UTF-8 are left out, since nothing could parse them.
pub fn sources() -> io::Result<Option<Vec<String>>> {
    let Some(directory) = source_directory() else {
        return Ok(None);
    };

    let mut paths = Vec::new();
    collect(&directory, &mut paths)?;
    paths.sort();

    let mut sources = Vec::new();
    for path in &paths {
        if let Some(source) = read_utf8(path)? {
            sources.push(source);
        }
    }

    Ok(Some(sources))
}

fn read_utf8(path: &Path) -> io::Result<Option<String>> {
    match fs::read_to_string(path) {
        Ok(source) => Ok(Some(source)),
        Err(error) if error.kind() == io::ErrorKind::InvalidData => Ok(None),
        Err(error) => Err(error),
    }
}

fn source_directory() -> Option<PathBuf> {
    if let Some(directory) = env::var_os(SOURCES_VARIABLE) {
        return Some(directory.into());
    }

    let home = env::home_dir()?;

    SDK_MANAGER_DIRECTORIES
        .iter()
        .find_map(|directory| current_samples(&home.join(directory)))
}

fn current_samples(manager_directory: &Path) -> Option<PathBuf> {
    let sdk = fs::read_to_string(manager_directory.join("current-sdk.cfg")).ok()?;
    let samples = Path::new(sdk.trim()).join("samples");

    samples.is_dir().then_some(samples)
}

fn collect(directory: &Path, paths: &mut Vec<PathBuf>) -> io::Result<()> {
    for entry in fs::read_dir(directory)? {
        let path = entry?.path();

        if path.is_dir() {
            collect(&path, paths)?;
        } else if path.extension().is_some_and(|extension| extension == "mc") {
            paths.push(path);
        }
    }

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn samples_come_from_the_current_sdk() {
        let directory = tempfile::tempdir().expect("temp dir");
        let sdk = directory.path().join("sdk");
        fs::create_dir_all(sdk.join("samples")).expect("create samples");
        fs::write(
            directory.path().join("current-sdk.cfg"),
            format!("{}\n", sdk.display()),
        )
        .expect("write config");

        assert_eq!(current_samples(directory.path()), Some(sdk.join("samples")));
    }

    #[test]
    fn a_missing_sdk_has_no_samples() {
        let directory = tempfile::tempdir().expect("temp dir");

        assert_eq!(current_samples(directory.path()), None);
    }

    #[test]
    fn only_monkey_c_files_are_collected() {
        let directory = tempfile::tempdir().expect("temp dir");
        let nested = directory.path().join("nested");
        fs::create_dir(&nested).expect("create nested");
        fs::write(nested.join("A.mc"), "").expect("write source");
        fs::write(nested.join("resources.xml"), "").expect("write resource");

        let mut paths = Vec::new();
        collect(directory.path(), &mut paths).expect("collects");

        assert_eq!(paths, vec![nested.join("A.mc")]);
    }

    #[test]
    fn files_that_are_not_utf8_are_skipped() {
        let directory = tempfile::tempdir().expect("temp dir");
        let latin1 = directory.path().join("Latin1.mc");
        let utf8 = directory.path().join("Utf8.mc");
        fs::write(&latin1, b"var name = \"caf\xe9\";").expect("write latin1");
        fs::write(&utf8, "var name = \"café\";").expect("write utf8");

        assert_eq!(read_utf8(&latin1).expect("reads"), None);
        assert_eq!(
            read_utf8(&utf8).expect("reads"),
            Some("var name = \"café\";".to_string())
        );
    }
}
