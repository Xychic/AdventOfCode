use std::collections::HashSet;

type Input = (Vec<Point>, HashSet<Point>);
type Point = (isize, isize);

/// Parser for 2026 Day 03 (`foggy_forest`)
///
/// # Panics
#[must_use]
pub fn parse(input: &str) -> Input {
    let mut tree_set = HashSet::new();
    let mut tree_vec = Vec::new();
    for (y, line) in input.trim().lines().enumerate() {
        for (x, char) in line.char_indices() {
            if char != '#' {
                continue;
            }
            let x = x.cast_signed();
            let y = y.cast_signed();
            tree_set.insert((x, y));
            tree_vec.push((x, y));
        }
    }
    (tree_vec, tree_set)
}

/// Solver for part 1 of 2026 Day 03 (`foggy_forest`)
///
/// # Panics
#[must_use]
pub fn part_1((tree_vec, tree_set): &Input) -> usize {
    let mut squares = 0;

    for (i, &(x1, y1)) in tree_vec.iter().enumerate() {
        for &(x2, y2) in tree_vec.iter().skip(i + 1) {
            if y1 != y2 {
                continue;
            }
            let delta = x2 - x1;
            if tree_set.contains(&(x1, y1 + delta)) && tree_set.contains(&(x2, y1 + delta)) {
                squares += 1;
            }
        }
    }

    squares
}

/// Solver for part 2 of 2026 Day 03 (`foggy_forest`)
///
/// # Panics
#[must_use]
pub fn part_2((tree_vec, tree_set): &Input) -> usize {
    let mut squares = 0;

    for (i, &(x1, y1)) in tree_vec.iter().enumerate() {
        for &(x2, y2) in tree_vec.iter().skip(i + 1) {
            let dx = x1 - x2;
            let dy = y1 - y2;

            let p3 = (x2 + dy, y2 - dx);
            let p4 = (x1 + dy, y1 - dx);

            if x1 < x2 && tree_set.contains(&p3) && tree_set.contains(&p4) {
                squares += 1;
            }
        }
    }

    squares
}
