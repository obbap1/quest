#[derive(Debug, Default)]
pub struct Quest {
    error_tolerance: f32,
    min: usize,
    max: usize,
    root: Node,
    length: usize,
    compress_after: usize,
}

#[derive(Clone, Debug, Default)]
pub struct Node {
    left: Option<Box<Node>>,
    right: Option<Box<Node>>,
    min: usize,
    max: usize,
    val: usize,
}

impl Node {
    fn is_leaf(&self) -> bool {
        self.left.is_none() && self.right.is_none()
    }

    fn is_singular(&self) -> bool {
        self.min == self.max
    }
}

impl Quest {
    fn build_tree(node: &mut Node, min: usize, max: usize, difference: usize) {
        if difference == 1 {
            return;
        }

        let diff = difference / 2;
        let right_min = min + diff;
        let left_max = right_min - 1;

        node.left = Some(Box::new(Node {
            min,
            max: left_max,
            ..Default::default()
        }));

        node.right = Some(Box::new(Node {
            min: right_min,
            max,
            ..Default::default()
        }));

        if let Some(ref mut left) = node.left {
            Quest::build_tree(left, min, left_max, diff);
        }
        if let Some(ref mut right) = node.right {
            Quest::build_tree(right, right_min, max, diff);
        }
    }

    fn insert_node(node: &mut Node, val: usize) {
        if node.is_leaf() {
            if node.is_singular() {
                if node.min == val {
                    node.val += 1;
                }
            } else {
                if (node.min..node.max + 1).contains(&val) {
                    node.val += 1;
                }
            }
            return;
        }

        if let Some(ref mut left) = node.left {
            if (left.min..left.max + 1).contains(&val) {
                Quest::insert_node(left, val);
            }
        }

        if let Some(ref mut right) = node.right {
            if (right.min..right.max + 1).contains(&val) {
                Quest::insert_node(right, val);
            }
        }
    }

    fn postorder(root: &mut Node, threshold: usize) -> usize {
        let left_value = if let Some(ref mut left) = root.left {
            Quest::postorder(left, threshold)
        } else {
            0
        };

        let right_value = if let Some(ref mut right) = root.right {
            Quest::postorder(right, threshold)
        } else {
            0
        };

        let sum = left_value + right_value + root.val;

        if sum <= threshold {
            root.left = None;
            root.right = None;
            root.val = sum;
        }

        sum
    }

    fn inorder_two(root: &Node, total: &mut usize, target: usize) {
        if let Some(ref left) = root.left {
            Quest::inorder_two(left, total, target)
        };

        if root.val > 0 {
            if root.max <= target {
                *total += root.val
            } else if !root.is_singular() && root.max >= target && root.min <= target {
                let range = root.max - root.min + 1;
                let numbers_below_threshold = if target != root.min {
                    target - root.min
                } else {
                    1
                };
                let estimate = (numbers_below_threshold as f32 / range as f32) * root.val as f32;
                let mut rounded_estimate = estimate.round() as usize;
                if rounded_estimate == 0 {
                    rounded_estimate = 1;
                }
                *total += rounded_estimate;
            }
        }

        if let Some(ref right) = root.right {
            Quest::inorder_two(right, total, target)
        };
    }

    fn inorder(
        root: &Node,
        threshold: usize,
        total: &mut usize,
        chosen: &mut Option<(usize, usize)>,
    ) {
        if chosen.is_some() {
            return;
        }

        if let Some(ref left) = root.left {
            Quest::inorder(left, threshold, total, chosen)
        };

        *total += root.val;

        if *total >= threshold && root.val > 0 {
            *chosen = Some((root.min, root.max));
        }

        if let Some(ref right) = root.right {
            Quest::inorder(right, threshold, total, chosen)
        };
    }

    pub fn new(min: usize, power_of_two: u32, error_tolerance: f32, compress_after: usize) -> Self {
        let difference = 2_usize.pow(power_of_two);

        let max = min + difference - 1;

        let mut root = Node {
            min,
            max,
            ..Default::default()
        };

        Quest::build_tree(&mut root, min, max, difference);

        Self {
            error_tolerance: if error_tolerance > 1.0 {
                1.0
            } else if error_tolerance < 0.0 {
                0.0
            } else {
                error_tolerance
            },
            min,
            max,
            root,
            compress_after,
            length: 0,
        }
    }

    pub fn insert(&mut self, val: usize) {
        let value = if val > self.max {
            self.max
        } else if val < self.min {
            self.min
        } else {
            val
        };

        Quest::insert_node(&mut self.root, value);
        // increment count
        self.length += 1;
        if self.length % self.compress_after == 0 {
            self.compress();
        }
    }

    pub fn quantile_query(&self, q: f32) -> Option<(usize, usize)> {
        assert!(
            q > 0.0 && q <= 1.0,
            "quantile has to range from 0 to 1 (0 to 100%)"
        );

        let target_rank = (self.length as f32 * q).ceil() as usize;

        let mut total = 0;
        let mut chosen = None;

        Quest::inorder(&self.root, target_rank, &mut total, &mut chosen);

        return chosen;
    }

    pub fn inverse_quantile_query(&self, num: usize) -> f32 {
        assert!(
            num >= self.min && num <= self.max,
            "num {} has to be in range [{},{}]",
            num,
            self.min,
            self.max
        );
        let mut total = 0;

        Quest::inorder_two(&self.root, &mut total, num);

        let val = total as f32 / self.length as f32;

        return (val * 100.0).round() / 100.0;
    }

    pub fn range_query(&self, min: usize, max: usize) -> usize {
        // run two inverse quantile queries.
        let mut min_total = 0;
        let mut max_total = 0;

        let new_min = if min > 0 { min - 1 } else { min };

        Quest::inorder_two(&self.root, &mut min_total, new_min);
        Quest::inorder_two(&self.root, &mut max_total, max);

        let diff = max_total - min_total;

        diff
    }

    pub fn compress(&mut self) {
        let threshold = self.error_tolerance * self.length as f32;
        Quest::postorder(&mut self.root, threshold as usize);
    }
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use super::*;
    use rand::{Rng, rng};

    #[test]
    fn test_queries() {
        let mut quest = Quest::new(1, 3, 0.1, 500);

        quest.insert(5);
        quest.insert(7);
        quest.insert(2);
        quest.insert(3);
        quest.insert(3);
        quest.insert(3);
        quest.insert(3);
        quest.insert(7);
        quest.insert(7);
        quest.insert(7);
        quest.insert(7);
        quest.insert(7);
        quest.insert(7);
        quest.insert(7);
        quest.insert(4);

        // p90 should be 7. (0.9 * 15 = 14th item)
        // [2, 3, 3, 3, 3, 4, 5, 7, 7, 7, 7, 7, 7, 7, 7]
        assert_eq!(quest.quantile_query(0.9), Some((7, 7)));
        assert_eq!(quest.inverse_quantile_query(7), 1.0);

        assert_eq!(quest.quantile_query(0.3), Some((3, 3)));
        assert_eq!(quest.inverse_quantile_query(3), 0.33);

        // numbers 4 and 5 are in the range of 4 and 5. The query is inclusive.
        assert_eq!(quest.range_query(4, 5), 2);
        assert_eq!(quest.range_query(2, 5), 7);
    }

    #[test]
    fn test_random_numbers() {
        let mut quest = Quest::new(1, 8, 0.5, 100);
        let mut rng = rng();
        let mut v = Vec::with_capacity(1000);
        let mut sset = HashMap::new();
        let mut counter_range = 0;
        let num1 = 12;
        let num2 = 57;
        for _ in 1..=1000 {
            let n = rng.random::<u8>();
            v.push(n);
            quest.insert(n as usize);
            if n >= num1 && n <= num2 {
                sset.entry(n).and_modify(|v| *v += 1).or_insert(1);
                counter_range += 1;
            }
        }
        v.sort();

        let mut mins = Vec::new();
        let mut maxs = Vec::new();
        let mut real_quantile_answers = Vec::new();
        let mut quantiles = Vec::new();

        let mut check_quantile = |index: usize| {
            let q = v[index] as usize;
            let Some((min, max)) = quest.quantile_query(index as f32 / 1000 as f32) else {
                panic!("quantile query panicked");
            };
            let quantile = index as f32 / 10 as f32;
            println!("Quantile {quantile}. Number: {q}. Min-Max [{min}, {max}]");
            mins.push(min);
            maxs.push(max);
            real_quantile_answers.push(q);
            quantiles.push(quantile);
        };

        let mut step = 50;

        while step < 1000 {
            check_quantile(step);
            step += 50;
        }

        let rq = quest.range_query(num1 as usize, num2 as usize);
        println!("Range Query: {rq}. Counter Range: {counter_range}");
        let mut dd: Vec<u8> = sset.keys().cloned().collect();
        dd.sort();
        for k in dd {
            println!("key {k} value {}", sset.get(&k).unwrap());
        }

        println!("mins: {mins:?}");
        println!("maxs: {maxs:?}");
        println!("quantiles: {quantiles:?}");
        println!("real_quantile_answers: {real_quantile_answers:?}");
        // assert!(
        //     rq.abs_diff(counter_range) < 2,
        //     "rq: {}. counter_range: {}",
        //     rq,
        //     counter_range
        // );
        panic!("just because");
    }
}
