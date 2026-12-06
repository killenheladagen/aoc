use aoc::aoc::aoc;
use std::collections::HashMap;
use std::collections::HashSet;
use std::fs::read_to_string;
use std::path::Path;

fn parse_connection_line(line: &str) -> (i32, Vec<i32>) {
    let mut dsv = line.splitn(2, "-");
    let a = dsv.next().unwrap().parse::<i32>().unwrap();
    let csv = dsv.next().unwrap().split(",");
    let v: Vec<i32> = csv.map(|x| x.parse::<i32>().unwrap()).collect();
    (a, v)
}

fn read_connection_lines(filename: &Path) -> Vec<(i32, Vec<i32>)> {
    read_to_string(filename)
        .unwrap()
        .lines()
        .map(|x| parse_connection_line(x))
        .collect()
}

struct Node {
    conns: HashSet<i32>,
}

struct Grid {
    nodes: HashMap<i32, Node>,
}

impl Grid {
    fn border_nodes(&self) -> Vec<i32> {
        self.nodes
            .iter()
            .filter(|n| n.1.conns.len() < 4)
            .map(|n| *n.0)
            .collect::<Vec<i32>>()
    }

    fn remove_node(&mut self, node_id: i32) {
        let node = self.nodes.remove(&node_id).unwrap();
        let conns = node.conns.iter().map(|x| *x).collect::<Vec<i32>>();
        for b in conns {
            self.nodes.entry(b).and_modify(|nb| {
                assert!(nb.conns.remove(&node_id));
            });
        }
    }
}

fn build_grid(filename: &Path) -> Grid {
    let mut grid = Grid { nodes: [].into() };
    for (a, edges) in read_connection_lines(filename) {
        let na = grid.nodes.entry(a).or_insert(Node { conns: [].into() });
        for b in edges {
            na.conns.insert(b);
            // Only create a->b here, since b->a requires a 2nd mutable borrow from grid.nodes
        }

        // Create b->a here, a bit suboptimal, since we possible process old edges too.
        let na = grid.nodes.get(&a).unwrap();
        for b in na.conns.clone().into_iter() {
            let nb = grid.nodes.entry(b).or_insert(Node { conns: [].into() });
            nb.conns.insert(a);
        }
    }
    grid
}

fn node_in_middle_of_grid(filename: &Path) -> i64 {
    let mut grid = build_grid(filename);
    while grid.nodes.len() > 1 {
        for b in grid.border_nodes() {
            grid.remove_node(b);
        }
    }
    grid.nodes.into_iter().next().unwrap().0 as i64
}

fn main() {
    aoc(node_in_middle_of_grid, 6);
}
