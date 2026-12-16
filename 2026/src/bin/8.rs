use aoc::aoc::{aoc_string, read_lines_into_hash};
use std::collections::HashMap;
use std::path::Path;
use std::str::FromStr;

fn extend_seed(seed: &str, step: usize) -> String {
    let slice = &seed[step - 1..2 * step - 1];
    let rev_slice: String = slice.chars().rev().collect();
    format!("{seed}{rev_slice}")
}

fn extend_and_retrieve_password(seed: &str, loc: (usize, usize)) -> String {
    let mut long_string = seed.to_string();
    for step in 1.. {
        if loc.0 + loc.1 < long_string.len() {
            return long_string[loc.0 - 1..loc.0 - 1 + loc.1].to_string();
        }
        long_string = extend_seed(&long_string, step);
    }
    "Never reached".to_string()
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
