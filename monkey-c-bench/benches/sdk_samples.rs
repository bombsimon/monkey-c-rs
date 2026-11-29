//! Parsing, formatting and linting of the SDK samples, in memory.

use criterion::{Criterion, Throughput, criterion_group, criterion_main};
use monkey_c_config::FormatSettings;
use monkey_c_linter::lint;
use monkey_c_parser::parser::{ParseOutput, Parser};

use std::hint::black_box;

fn sdk_samples(criterion: &mut Criterion) {
    let Some(sources) = monkey_c_bench::sources().expect("read the sources") else {
        eprintln!("skipping: no Connect IQ SDK found, set RAFIKI_BENCH_SOURCES to a directory");

        return;
    };

    // Arbitrary directories can hold files we can't parse yet, which would skew every timing.
    let parsed: Vec<(&str, ParseOutput)> = sources
        .iter()
        .filter_map(|source| Some((source.as_str(), parse(source)?)))
        .collect();

    let skipped = sources.len() - parsed.len();
    if skipped > 0 {
        eprintln!(
            "skipping {skipped} of {} files that don't parse",
            sources.len()
        );
    }

    let bytes: usize = parsed.iter().map(|(source, _)| source.len()).sum();

    let mut group = criterion.benchmark_group("sdk-samples");
    group.throughput(Throughput::Bytes(bytes as u64));

    group.bench_function("parse", |bencher| {
        bencher.iter(|| {
            for (source, _) in &parsed {
                black_box(parse(source));
            }
        });
    });

    group.bench_function("format", |bencher| {
        let settings = FormatSettings::default();

        bencher.iter(|| {
            for (source, output) in &parsed {
                black_box(settings.formatter().format(source, output));
            }
        });
    });

    group.bench_function("lint", |bencher| {
        bencher.iter(|| {
            for (source, output) in &parsed {
                black_box(lint(output, source));
            }
        });
    });

    group.finish();
}

fn parse(source: &str) -> Option<ParseOutput> {
    Parser::new(source).parse().ok()
}

criterion_group!(benches, sdk_samples);

criterion_main!(benches);
