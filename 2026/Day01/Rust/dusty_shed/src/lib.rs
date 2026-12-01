use std::collections::HashMap;

type Input<'a> = Vec<usize>;

/// Parser for 2026 Day 01 (`dusty_shed`)
///
/// # Panics
#[must_use]
pub fn parse(input: &str) -> Input<'_> {
    let mut counts = HashMap::new();
    for x in input.trim().lines().map(|x| x.parse::<usize>().unwrap()) {
        *counts.entry(x).or_default() += 1;
    }

    let mut keys: Vec<usize> = counts.keys().copied().collect();
    keys.sort_by_cached_key(|x| usize::MAX - counts.get(x).unwrap());

    keys
}

/// Solver for part 1 of 2026 Day 01 (`dusty_shed`)
///
/// # Panics
#[must_use]
pub fn part_1(input: &Input) -> usize {
    input.iter().take(3).product()
}

/// Solver for part 2 of 2026 Day 01 (`dusty_shed`)
///
/// # Panics
#[must_use]
pub fn part_2(input: &Input) -> usize {
    input.iter().rev().take(3).product()
}
