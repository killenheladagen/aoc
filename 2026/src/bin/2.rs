use std::env;
use std::fs::read_to_string;
use std::path::Path;
use std::path::PathBuf;

fn read_roygbv_file<P: AsRef<Path>>(filename: P) -> Vec<i32> {
    let colors = "roygbv";
    read_to_string(filename)
        .unwrap()
        .trim_end()
        .chars()
        .map(|x| colors.find(x).unwrap() as i32)
        .collect()
}

fn travel_distance(filename: &Path) -> i64 {
    let mut distance: i64 = 0;
    let mut pos: i32 = 0;
    for inst in read_roygbv_file(filename) {
        distance += ((inst + 6 - pos + 5) % 6 + 1) as i64;
        pos = inst;
    }
    distance
}

fn data_dir() -> PathBuf {
    Path::new("data").join(env::current_exe().unwrap().file_name().unwrap())
}

fn aoc(func: fn(&Path) -> i64, test_result: i64) {
    assert_eq!(test_result, func(&data_dir().join("test.txt")));
    println!("{}", func(&data_dir().join("input.txt")));
}

fn main() {
    aoc(travel_distance, 16);
}
