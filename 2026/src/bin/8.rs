use aoc::aoc::{aoc_string, read_lines_into_hash};
use std::collections::HashMap;
use std::iter::repeat;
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
    let cap = loc.0 + loc.1;
    let mut long_string = Vec::with_capacity(cap);
    long_string.extend_from_slice(&seed.as_bytes());
    long_string.extend(repeat(0).take(cap - seed.len()));
    let password: Vec<u8> = (loc.0 - 1..loc.0 - 1 + loc.1)
        .map(|mut index| {
            loop {
                let c = long_string[index];
                if c != 0 {
                    return c;
                }
                index = source_char(seed.len(), index);
            }
        })
        .collect();
    String::from_utf8_lossy(&password).to_string()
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
