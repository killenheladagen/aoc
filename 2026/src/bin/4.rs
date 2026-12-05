use aoc::aoc::aoc;
use regex::Regex;
use std::fs::read_to_string;
use std::iter;
use std::path::Path;

fn repeat_string(start: &str, len: usize) -> String {
    let reps = ((len as f64) / (start.len() as f64)).ceil() as usize;
    let extended = iter::repeat(start)
        .take(reps)
        .map(|s| s.to_string())
        .reduce(|a: String, b: String| a + &b)
        .unwrap();
    extended[..len].to_string()
}

fn expand_dots(pattern: &str) -> Vec<String> {
    match pattern.find('.') {
        None => vec![pattern.to_string()],
        Some(q) => "roygbv"
            .chars()
            .map(|c| {
                let mut refined = pattern.to_string();
                refined.replace_range(q..q + 1, &c.to_string());
                expand_dots(&refined)
            })
            .into_iter()
            .flatten()
            .collect(),
    }
}

fn fewest_number_of_barcode_instructions(barcode: &str) -> usize {
    if barcode.len() <= 1 {
        return 1;
    }
    let re = Regex::new(&barcode).unwrap();
    for pat_len in 1..barcode.len() + 1 {
        let expanded = expand_dots(&barcode[..pat_len]);
        for short_pat in expanded {
            let extended_pat = repeat_string(&short_pat, barcode.len());
            if re.is_match(&extended_pat) {
                return pat_len;
            }
        }
    }
    panic!("The last iteration should have matched the original barcode!")
}

fn total_fewest_number_of_barcode_instructions(filename: &Path) -> i64 {
    read_to_string(filename)
        .unwrap()
        .lines()
        .map(|x| {
            fewest_number_of_barcode_instructions(&(x.trim_matches('?').replace("?", "."))) as i64
        })
        .reduce(|a, b| a + b)
        .unwrap()
}

fn fewest_number_of_joined_barcode_instructions(filename: &Path) -> i64 {
    let long_barcode = read_to_string(filename)
        .unwrap()
        .lines()
        .map(|s| s.to_string())
        .reduce(|a: String, b: String| a + &b)
        .unwrap();
    fewest_number_of_barcode_instructions(&(long_barcode.trim_matches('?').replace("?", ".")))
        as i64
}

fn main() {
    assert_eq!(fewest_number_of_barcode_instructions("o..v...y"), 5);
    aoc(total_fewest_number_of_barcode_instructions, 31);
    aoc(fewest_number_of_joined_barcode_instructions, 16);
}
