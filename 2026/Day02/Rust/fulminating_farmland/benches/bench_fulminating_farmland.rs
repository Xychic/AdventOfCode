use criterion::{criterion_group, criterion_main, Criterion};
use fulminating_farmland::{parse, part_1, part_2};
use std::fs;

/// Benchmark for part 1 of 2026 Day 02 (`fulminating_farmland`)
///
/// # Panics
pub fn criterion_benchmark(c: &mut Criterion) {
    let raw_input = fs::read_to_string("../../input.txt").expect("error reading file");
    let input = parse(&raw_input);
    c.bench_function("2026::Day02::parse", |b| b.iter(|| parse(&raw_input)));
    c.bench_function("2026::Day02::part 1", |b| b.iter(|| part_1(&input)));
    c.bench_function("2026::Day02::part 2", |b| b.iter(|| part_2(&input)));
}

criterion_group!(benches, criterion_benchmark);
criterion_main!(benches);
