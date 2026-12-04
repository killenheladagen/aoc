use std::cmp::min;
use std::env;
use std::fs::read_to_string;
use std::path::Path;
use std::path::PathBuf;

fn read_map<P: AsRef<Path>>(filename: P) -> Vec<String> {
    read_to_string(filename)
        .unwrap()
        .lines()
        .map(|x| String::from(x.trim_end()))
        .collect()
}

fn map_width(map: &Vec<String>) -> usize {
    map[0].len()
}

fn map_height(map: &Vec<String>) -> usize {
    map.len()
}

struct Turtle {
    pos: Vec<i64>,
    dir: Vec<i32>,
}

impl Turtle {
    fn forward(&mut self, steps: i32) {
        for dim in 0..2 {
            self.pos[dim] += (steps * self.dir[dim]) as i64;
        }
    }

    fn right(&mut self) {
        self.dir = match self.dir[0] {
            1 => vec![0, 1],
            -1 => vec![0, -1],
            _ => match self.dir[1] {
                1 => vec![-1, 0],
                -1 => vec![1, 0],
                _ => panic!("Unknown dir"),
            },
        }
    }
}

fn at(map: &Vec<String>, t: &Turtle) -> Option<char> {
    map.get(t.pos[1] as usize)?.chars().nth(t.pos[0] as usize)
}

fn number_of_squares_ex(filename: &Path, rotation: bool) -> i64 {
    let map = read_map(filename);
    let w = map_width(&map);
    let h = map_height(&map);
    let min_dim = min(w, h);
    let mut count: i64 = 0;
    for side in 1..min_dim {
        let max_offs: i64 = if rotation { side as i64 } else { 1 };
        for x in 0..(w - side) {
            for y in 0..(h - side) {
                for offs in -max_offs..max_offs {
                    let mut pos = Turtle {
                        pos: vec![x as i64, y as i64],
                        dir: vec![1, 0],
                    };
                    let mut corners: i32 = 0;
                    for _ in 0..4 {
                        corners += if at(&map, &pos) == Some('#') { 1 } else { 0 };
                        pos.forward(side as i32);
                        pos.right();
                        pos.forward(offs as i32);
                    }
                    count += if corners == 4 { 1 } else { 0 };
                }
            }
        }
    }
    count
}

/*
0...1
.   .
.   .
.   .
3...2

    1
0....
 .  .
 .  .
 ....2
 3
 */

fn number_of_squares(filename: &Path) -> i64 {
    number_of_squares_ex(filename, false)
}

fn number_of_rotated_squares(filename: &Path) -> i64 {
    number_of_squares_ex(filename, true)
}

fn data_dir() -> PathBuf {
    Path::new("data").join(env::current_exe().unwrap().file_name().unwrap())
}

fn aoc(func: fn(&Path) -> i64, test_result: i64) {
    assert_eq!(test_result, func(&data_dir().join("test.txt")));
    println!("{}", func(&data_dir().join("input.txt")));
}

fn main() {
    aoc(number_of_squares, 5);
    aoc(number_of_rotated_squares, 6);
}
