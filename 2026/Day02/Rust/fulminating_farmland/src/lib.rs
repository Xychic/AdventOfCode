use std::collections::HashMap;

type Input = Vec<usize>;

/// Parser for 2026 Day 02 (`fulminating_farmland`)
///
/// # Panics
#[must_use]
pub fn parse(input: &str) -> Input {
    input
        .trim()
        .chars()
        .map(|c| match c {
            'r' => 0,
            'o' => 1,
            'y' => 2,
            'g' => 3,
            'b' => 4,
            'v' => 5,
            _ => unreachable!(),
        })
        .collect()
}

/// Solver for part 1 of 2026 Day 02 (`fulminating_farmland`)
///
/// # Panics
#[must_use]
pub fn part_1(input: &Input) -> usize {
    let mut pos = 0;
    let mut steps = 0;

    for &x in input {
        steps += 1 + (5 + x - pos) % 6;
        pos = x;
    }

    steps
}

/// Solver for part 2 of 2026 Day 02 (`fulminating_farmland`)
///
/// # Panics
#[must_use]
pub fn part_2(input: &Input) -> usize {
    let mut counts: HashMap<_, usize> = HashMap::new();
    for &x in input {
        *counts.entry(x).or_default() += 1;
    }

    let mut pos = 0;
    let mut steps = 0;

    while !counts.is_empty() {
        steps += 6;
        pos += 6;
        while !counts.contains_key(&(pos % 6)) {
            pos -= 1;
            steps -= 1;
        }
        let entry = counts.entry(pos % 6).or_default();
        *entry -= 1;

        steps += 6 * *entry;

        counts.remove(&(pos % 6));
    }

    steps
}
