use aoc::aoc::{aoc_string, read_lines_into_hash};
use std::collections::HashMap;
use std::path::Path;
use std::str::FromStr;

fn length_after_step(seed_len: usize, step: usize) -> usize {
    seed_len + ((step + 1) * step) / 2
}

fn step_with_length(seed_len: usize, len: usize) -> f64 {
    // len = seed_len + ((step + 1) * step) / 2
    (0.25 + 2.0 * (len - seed_len) as f64).sqrt() - 0.5
}

fn source_char(seed_len: usize, index: usize) -> usize {
    if index < seed_len {
        panic!("No source: {index} < {seed_len}");
    }
    let step = step_with_length(seed_len, index).floor() as usize + 1;
    let offs = length_after_step(seed_len, step - 1);
    2 * (step - 1) - index + offs
}

fn extend_and_retrieve_password(seed: &str, loc: (usize, usize)) -> String {
    (loc.0 - 1..loc.0 - 1 + loc.1)
        .map(|mut index| {
            while index >= seed.len() {
                index = source_char(seed.len(), index);
            }
            seed.chars().nth(index).unwrap()
        })
        .collect()
}

fn get_and_parse<T: FromStr>(hash: &HashMap<String, String>, key: &str) -> Option<T> {
    hash.get(key)?.parse().ok()
}

fn password(filename: &Path, start_offset: usize) -> String {
    let input = read_lines_into_hash(filename, ": ");
    let seed = input.get("Seed").unwrap();
    let loc = (
        get_and_parse::<usize>(&input, "Password start").unwrap() + start_offset,
        get_and_parse::<usize>(&input, "Password length").unwrap(),
    );
    extend_and_retrieve_password(seed, loc)
}

fn password_a(filename: &Path) -> String {
    password(filename, 0)
}

fn password_b(filename: &Path) -> String {
    password(filename, 100000000000000)
}

fn main() {
    aoc_string(password_a, "dceacbed");
    aoc_string(password_b, "edebcaac");
}
