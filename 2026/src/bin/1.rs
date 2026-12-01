use std::collections::HashMap;
use std::fs::read_to_string;

fn read_numbers_file(filename: &str) -> Vec<i64> {
    read_to_string(filename)
        .unwrap()
        .lines()
        .map(|x| x.parse::<i64>().unwrap())
        .collect()
}

fn prod_of_frequent_numbers(n: usize, least_frequent: bool, filename: &str) -> i64 {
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

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn prod_of_3_most_frequent_numbers() {
        assert_eq!(
            186276,
            prod_of_frequent_numbers(3, false, "data/1/test.txt")
        );
    }

    #[test]
    fn prod_of_3_least_frequent_numbers() {
        assert_eq!(193050, prod_of_frequent_numbers(3, true, "data/1/test.txt"));
    }
}

fn main() {
    println!("{}", prod_of_frequent_numbers(3, false, "data/1/input.txt"));
    println!("{}", prod_of_frequent_numbers(3, true, "data/1/input.txt"));
}
