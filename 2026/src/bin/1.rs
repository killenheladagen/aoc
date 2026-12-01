use std::collections::HashMap;
use std::fs::read_to_string;

fn read_numbers_file(filename: &str) -> Vec<i64> {
    read_to_string(filename)
        .unwrap()
        .lines()
        .map(|x| x.parse::<i64>().unwrap())
        .collect()
}

fn prod_of_frequent_numbers(n: usize, filename: &str) -> i64 {
    let numbers: Vec<i64> = read_numbers_file(filename);
    let mut freqs: HashMap<i64, usize> = HashMap::new();
    for x in &numbers {
        *freqs.entry(*x).or_default() += 1;
    }
    let mut numbers = freqs.keys().cloned().collect::<Vec<i64>>();
    numbers.sort_by(|a, b| {
        freqs
            .get(b)
            .copied()
            .unwrap()
            .cmp(&freqs.get(a).copied().unwrap())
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
    fn prod_of_3_frequent_numbers() {
        assert_eq!(186276, prod_of_frequent_numbers(3, "data/1/test.txt"));
    }
}

fn main() {
    println!("{}", prod_of_frequent_numbers(3, "data/1/input.txt"));
}
