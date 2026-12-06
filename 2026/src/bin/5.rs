use aoc::aoc::aoc;
use std::collections::HashSet;
use std::fs::read_to_string;
use std::path::Path;

fn read_to_words(filename: &Path) -> Vec<String> {
    read_to_string(filename)
        .unwrap()
        .split_ascii_whitespace()
        .map(|x| x.to_string())
        .collect::<Vec<String>>()
}

fn read_buttons(filename: &Path) -> Vec<String> {
    read_to_words(filename)
        .into_iter()
        .map(|x| x.trim_start_matches("[").trim_end_matches("]").to_string())
        .collect::<Vec<String>>()
}

fn press_button(button: &str, shown: i64) -> i64 {
    match button {
        "oct" => format!("{:o}", shown).parse::<i64>().unwrap(),
        "bksp" => shown / 10,
        _ => {
            let c0 = button.chars().nth(0).unwrap();
            let c1 = button.chars().nth(1);
            let c3 = button.chars().nth(3);
            match c0 {
                '*' => shown * c1.unwrap().to_digit(10).unwrap() as i64,
                '/' => shown / c1.unwrap().to_digit(10).unwrap() as i64,
                _ => match button.len() {
                    1 => shown * 10 + c0.to_digit(10).unwrap() as i64,
                    _ => format!("{}", shown)
                        .replace(&c0.to_string(), &c3.unwrap().to_string())
                        .parse::<i64>()
                        .unwrap(),
                },
            }
        }
    }
}

fn press_all_buttons(
    numbers_reached: &mut HashSet<i64>,
    buttons: &Vec<String>,
    shown: i64,
    presses_left: i64,
) {
    numbers_reached.insert(shown);
    if presses_left > 0 {
        for b in buttons {
            press_all_buttons(
                numbers_reached,
                buttons,
                press_button(&b, shown),
                presses_left - 1,
            );
        }
    }
}

fn sum_of_every_number_reachable_in_most_3_presses(filename: &Path) -> i64 {
    let buttons = read_buttons(filename);
    let mut numbers_reached = HashSet::new();
    press_all_buttons(&mut numbers_reached, &buttons, 0, 3);
    numbers_reached
        .iter()
        .cloned()
        .reduce(|a, b| a + b)
        .unwrap()
}

fn main() {
    aoc(sum_of_every_number_reachable_in_most_3_presses, 4268);
}
