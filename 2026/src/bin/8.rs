use aoc::aoc::{aoc_string, read_lines_into_hash};
use std::collections::HashMap;
use std::path::Path;
use std::str::FromStr;

fn extend_seed(seed: &mut String, step: usize) {
    let slice = &seed[step - 1..2 * step - 1];
    let rev_slice: String = slice.chars().rev().collect();
    seed.push_str(&rev_slice);
}

fn extend_and_retrieve_password(seed: &str, loc: (usize, usize)) -> String {
    let mut long_string = String::with_capacity(loc.0 + loc.1);
    long_string.push_str(seed);
    for step in 1.. {
        if loc.0 + loc.1 < long_string.len() {
            return long_string[loc.0 - 1..loc.0 - 1 + loc.1].to_string();
        }
        extend_seed(&mut long_string, step);
        println!("{}", long_string);
    }
    panic!("Never reached");
}

fn get_and_parse<T: FromStr>(hash: &HashMap<String, String>, key: &str) -> Option<T> {
    hash.get(key)?.parse().ok()
}

fn password(filename: &Path) -> String {
    let input = read_lines_into_hash(filename, ": ");
    let seed = input.get("Seed").unwrap();
    let loc = (
        get_and_parse::<usize>(&input, "Password start").unwrap(),
        get_and_parse::<usize>(&input, "Password length").unwrap(),
    );
    extend_and_retrieve_password(seed, loc)
}

fn main() {
    aoc_string(password, "dceacbed");
}
