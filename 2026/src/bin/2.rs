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

fn only_zeros(v: &Vec<i64>) -> bool {
    for x in v {
        if *x != 0 {
            return false;
        }
    }
    true
}

fn longest_travel_distance(filename: &Path) -> i64 {
    let mut inst_counts = vec![0, 0, 0, 0, 0, 0];
    for inst in read_roygbv_file(filename) {
        inst_counts[inst as usize] += 1;
    }
    let mut distance: usize = 0;
    let mut cur_pos: usize = 0;

    while !only_zeros(&inst_counts) {
        let mut next_pos = cur_pos;
        while inst_counts[next_pos] == 0 {
            next_pos = (next_pos + 5) % 6;
        }
        inst_counts[next_pos] -= 1;
        distance += (next_pos + 5 - cur_pos) % 6 + 1;
        cur_pos = next_pos;
    }
    distance as i64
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
    aoc(longest_travel_distance, 25);
}
