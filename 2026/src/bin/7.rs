use aoc::aoc::aoc_string;
use regex::regex;
use std::collections::HashMap;
use std::fs::read_to_string;
use std::path::Path;

fn coordinates(location: &str, hints: &HashMap<String, String>) -> (i32, i32) {
    let text = hints
        .get(location)
        .expect(&format!("{} not found", location));

    if let Some(matched) = regex!(r"at (\w+)\,(\w+)").captures(text) {
        (matched[1].parse().unwrap(), matched[2].parse().unwrap())
    } else if let Some(matched) = regex!(r"between (\w+) and (\w+)").captures(text) {
        let a = coordinates(&matched[1], hints);
        let b = coordinates(&matched[2], hints);
        ((a.0 + b.0) / 2, (a.1 + b.1) / 2)
    } else if let Some(matched) = regex!(r"(.+),(.+) from (\w+)").captures(text) {
        let x: i32 = matched[1].parse().unwrap();
        let y: i32 = matched[2].parse().unwrap();
        let a = coordinates(&matched[3], hints);
        (a.0 + x, a.1 + y)
    } else {
        panic!("Cannot interpret '{}'", text);
    }
}

fn read_hints_file(filename: &Path) -> HashMap<String, String> {
    read_to_string(filename)
        .unwrap()
        .lines()
        .map(|x| {
            let (loc, text) = x.split_once(" is ").unwrap();
            (loc.to_string(), text.to_string())
        })
        .collect()
}

fn location_of_shovel(filename: &Path) -> String {
    let hints = read_hints_file(filename);
    let (x, y) = coordinates("SHOVEL", &hints);
    format!("{},{}", &x, &y)
}

fn main() {
    aoc_string(location_of_shovel, "10185,13797".to_string());
}
