_default:
  @just --list

# Pass criterion flags to compare, like `--save-baseline main` and then `--baseline main`
bench *flags:
    cargo bench -p monkey-c-bench --bench sdk_samples -- {{flags}}

clippy:
    cargo clippy --workspace --all-features --all-targets -- -D warnings

doc:
    RUSTDOCFLAGS="-D warnings" cargo doc --workspace --all-features --no-deps --keep-going

docs:
    mdbook build docs
    lychee --offline --include-fragments --index-files index.html --exclude-path docs/book/404.html --no-progress docs/book

# Pass `--check` to report unformatted files instead of fixing them, like CI
format *flags:
    cargo fmt --all {{flags}}

test:
    cargo test --workspace --all-features

update-docs:
    UPDATE_DOCS=1 cargo test -p monkey-c-linter --test rule_docs
