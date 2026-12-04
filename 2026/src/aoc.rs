use std::env;
use std::path::Path;
use std::path::PathBuf;

fn data_dir() -> PathBuf {
    Path::new("data").join(env::current_exe().unwrap().file_name().unwrap())
}

pub fn aoc(func: fn(&Path) -> i64, test_result: i64) {
    assert_eq!(func(&data_dir().join("test.txt")), test_result);
    println!("{}", func(&data_dir().join("input.txt")));
}
