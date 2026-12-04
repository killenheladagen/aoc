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

fn at(map: &Vec<String>, x: usize, y: usize) -> char {
    map[y].chars().nth(x).unwrap()
}

fn number_of_squares(filename: &Path) -> i64 {
    let map = read_map(filename);
    let w = map_width(&map);
    let h = map_height(&map);
    let min_dim = min(w, h);
    let mut count: i64 = 0;
    for side in 1..min_dim {
        for x in 0..(w - side) {
            for y in 0..(h - side) {
                if at(&map, x, y) == '#'
                    && at(&map, x + side, y) == '#'
                    && at(&map, x, y + side) == '#'
                    && at(&map, x + side, y + side) == '#'
                {
                    count += 1;
                }
            }
        }
    }
    count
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
}
