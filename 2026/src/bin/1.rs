use std::collections::HashMap;
use std::env;
use std::fs::read_to_string;
use std::path::Path;
use std::path::PathBuf;

fn read_numbers_file<P: AsRef<Path>>(filename: P) -> Vec<i64> {
    read_to_string(filename)
        .unwrap()
        .lines()
        .map(|x| x.parse::<i64>().unwrap())
        .collect()
}

fn prod_of_frequent_numbers<P: AsRef<Path>>(n: usize, least_frequent: bool, filename: P) -> i64 {
    let numbers: Vec<i64> = read_numbers_file(filename);
    let mut freqs: HashMap<i64, usize> = HashMap::new();
    for x in &numbers {
        *freqs.entry(*x).or_default() += 1;
    }
    let mut numbers = freqs.keys().cloned().collect::<Vec<i64>>();
    numbers.sort_by(|a, b| {
        let fa = freqs.get(a).copied().unwrap();
        let fb = freqs.get(b).copied().unwrap();
        if least_frequent {
            fa.cmp(&fb)
        } else {
            fb.cmp(&fa)
        }
    });
    let mut prod: i64 = 1;
    for i in 0..n {
        prod *= numbers[i];
    }
    prod
}

fn prod_of_3_most_frequent_numbers(filename: &Path) -> i64 {
    prod_of_frequent_numbers(3, false, filename)
}

fn prod_of_3_least_frequent_numbers(filename: &Path) -> i64 {
    prod_of_frequent_numbers(3, true, filename)
}

fn data_dir() -> PathBuf {
    Path::new("data").join(env::current_exe().unwrap().file_name().unwrap())
}

fn aoc(func: fn(&Path) -> i64, test_result: i64) {
    assert_eq!(test_result, func(&data_dir().join("test.txt")));
    println!("{}", func(&data_dir().join("input.txt")));
}

fn main() {
    aoc(prod_of_3_most_frequent_numbers, 186276);
    aoc(prod_of_3_least_frequent_numbers, 193050);
}
