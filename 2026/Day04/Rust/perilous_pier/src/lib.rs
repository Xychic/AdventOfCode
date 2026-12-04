type Input<'a> = Vec<&'a str>;

/// Parser for 2026 Day 04 (`perilous_pier`)
///
/// # Panics
#[must_use]
pub fn parse(input: &str) -> Input<'_> {
    input.trim().lines().collect()
}

/// Solver for part 1 of 2026 Day 04 (`perilous_pier`)
///
/// # Panics
#[must_use]
pub fn part_1(input: &Input) -> usize {
    input.iter().copied().map(solve).sum()
}

fn solve(line: &str) -> usize {
    'outer: for i in 1..=line.len() {
        for d in 0..i {
            let mut filtered = line
                .char_indices()
                .filter(|&(i, c)| c != '?' && (i + d) % i == 0);
            if match filtered.next() {
                Some((_, first)) => filtered.any(|(_, c)| c != first),
                None => false,
            } {
                continue 'outer;
            }
        }

        return i;
    }
    unreachable!()
}

/// Solver for part 2 of 2026 Day 04 (`perilous_pier`)
///
/// # Panics
#[must_use]
pub fn part_2(input: &Input) -> usize {
    solve(&input.iter().fold(String::new(), |acc, x| acc + x))
}
