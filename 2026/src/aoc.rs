use std::collections::HashMap;
use std::env;
use std::fs::read_to_string;
use std::path::Path;
use std::path::PathBuf;

fn data_dir() -> PathBuf {
    Path::new("data").join(env::current_exe().unwrap().file_name().unwrap())
}

pub fn aoc(func: fn(&Path) -> i64, test_result: i64) {
    assert_eq!(func(&data_dir().join("test.txt")), test_result);
    println!("{}", func(&data_dir().join("input.txt")));
}

pub fn aoc_string(func: fn(&Path) -> String, test_result: String) {
    assert_eq!(func(&data_dir().join("test.txt")), test_result);
    let res = func(&data_dir().join("input.txt"));
    println!("{}", &res);
}

pub fn read_lines_into_hash(filename: &Path, separator: &str) -> HashMap<String, String> {
    read_to_string(filename)
        .unwrap()
        .lines()
        .map(|x| {
            let (key, value) = x.split_once(separator).unwrap();
            (key.to_string(), value.to_string())
        })
        .collect()
}
