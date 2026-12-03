use foggy_forest::{parse, part_1, part_2};
use std::{fs, time::Instant};

fn main() {
    let mut start = Instant::now();
    let raw_input = fs::read_to_string("../../../input.txt").expect("error reading file");
    let input = parse(&raw_input);
    println!("Parsed input in {:?}", start.elapsed());

    start = Instant::now();
    println!("Part 1: {:?}, took {:?}", part_1(&input), start.elapsed());
    start = Instant::now();
    println!("Part 2: {:?}, took {:?}", part_2(&input), start.elapsed());
}

#[cfg(test)]
mod tests {
    use rstest::rstest;

    use super::*;

    #[rstest]
    #[case("#...#\n.....\n.....\n.....\n#...#", 1)]
    #[case(".#..#\n.....\n.....\n.#..#\n.....", 1)]
    #[case(".....\n.....\n.##..\n.##..\n.....", 1)]
    #[case("#.###\n.##.#\n##.##\n.#.#.\n.##.#", 1)]
    #[case("#..#\n.##.\n.##.\n#..#", 2)]
    #[case("#...#\n.....\n..#.#\n.....\n#.#.#", 2)]
    #[case("#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#", 2)]
    #[case(".##..\n.##.#\n.....\n#.##.\n..##.", 2)]
    #[case("#.#.#\n.....\n#.#.#\n.....\n#.#.#", 5)]
    #[case("#####\n#####\n#####\n#####\n#####", 30)]
    fn test_part_1(#[case] input: &str, #[case] answer: usize) {
        assert_eq!(part_1(&parse(input)), answer);
    }

    #[rstest]
    #[case("#...#\n.....\n.....\n.....\n#...#", 1)]
    #[case(".#...\n....#\n.....\n#....\n...#.", 1)]
    #[case("..#..\n.....\n#...#\n.....\n..#..", 1)]
    #[case("....#..\n.......\n#......\n.......\n......#\n.......\n..#....", 1)]
    #[case("#..#..#\n.......\n.......\n#..#..#\n.......\n.......\n#..#..#", 6)]
    #[case("..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#..", 6)]
    #[case("#.###\n.##.#\n##.##\n.#.#.\n.##.#", 5)]
    #[case("#######\n#######\n#######\n#######\n#######\n#######\n#######", 196)]
    fn test_part_2(#[case] input: &str, #[case] answer: usize) {
        assert_eq!(part_2(&parse(input)), answer);
    }
}
