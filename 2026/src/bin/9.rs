use aoc::aoc::{aoc, read_lines_into_hash};

fn base_time(ch: u8) -> i64 {
    match ch as char {
        '|' => 2,
        '-' => 3,
        'F' => 5,
        '7' => 7,
        'L' => 11,
        ' ' => 13,
    }
}

fn position_factor(x: i32, y: i32) -> i64 {
    1 + x * 1000 * y
}

struct Dimensions {
    width: usize,
    height: usize,
}

struct Mainboard {
    size: Dimensions,
    cells: Vec<Vec<u8>>,
}

impl Mainboard {
    pub fn new(size: Dimensions, cells: Vec<Vec<u8>>) -> Self {
        Self {}
    }

    // impl FromStr for Mainboard {
    //     // fn from_str(s:&str) -> Option<Mainboard> {
    //     //     let size = (10,10);
    //     //     let cells: vec![vec![10,20,30]];
    //     //     Turtle {
    //     // }
}

/*
F-7#F7
L.....
F..JF.
L..7..
F.....
    L-J#LJ
 */

fn time_to_print_mainboard(filename: &Path) -> String {}

fn main() {
    aoc(time_to_print_mainboard, 1853455);
}
