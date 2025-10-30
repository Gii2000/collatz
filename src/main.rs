#![feature(bigint_helper_methods)]

use std::collections::VecDeque;

#[allow(non_snake_case)]
fn N(n: u64) -> num::BigUint {
    num::BigUint::from(n)
}

fn main() {
    if true {
        test();

        return;
    }

    let label = "5^500_000_000";

    let n = N(5).pow(500_000_000);

    println!("Solving: {label}");

    let n = deque(n);

    let start = std::time::Instant::now();

    let (even_iterations, odd_iterations) = collatz(n);

    let computation_time = start.elapsed();

    let iterations = even_iterations + odd_iterations;

    println!(
        "Solved in {:.3} seconds",
        computation_time.as_millis() as f64 / 1000.0
    );

    println!("Path length: {}", iterations + 1);

    println!("Even steps: {even_iterations}");
    println!(" Odd steps: {odd_iterations}");

    println!(
        "Even ratio: {:.2}%",
        even_iterations as f64 / iterations as f64 * 100.0
    );
}

fn deque(n: num::BigUint) -> VecDeque<u128> {
    n.iter_u64_digits()
        .collect::<Vec<_>>()
        .chunks(2)
        .map(|digits| digits[0] as u128 | ((*digits.get(1).unwrap_or(&0) as u128) << 64))
        .collect()
}

fn collatz(mut n: VecDeque<u128>) -> (u64, u64) {
    let mut even_iterations = 0;
    let mut odd_iterations = 0;

    const W: usize = 8;
    const B: usize = 80;
    const P: u64 = 128;

    while n.len() > 0 {
        let mut carry = [0; W];
        let mut multiply = [0; W];
        multiply[0] = 1;
        let mut multiplications = 0;

        let mut temp;

        'a: while let Some(mut digit) = n.pop_front() {
            //       d0
            //  * m1 m0
            //  + c1 c0
            // --------
            // c1 c0 d0

            (temp, carry[0]) = digit.carrying_mul_add(multiply[0], 0, carry[0]);
            for i in 1..W {
                (carry[i - 1], carry[i]) =
                    digit.carrying_mul_add(multiply[i], carry[i - 1], carry[i]);
            }
            digit = temp;

            while digit > 0 {
                if n.len() == 0 && digit.count_ones() == 1 && carry.iter().all(|x| *x == 0) {
                    even_iterations += digit.trailing_zeros() as u64;

                    break 'a;
                }

                //    c1 c0 d0
                //  *        3
                //  +       p2
                //  ----------
                //    c1 c0 d0

                (digit, temp) = digit.carrying_mul_add(3, 0, 1 << digit.trailing_zeros());
                for i in 0..=multiplications / B {
                    (carry[i], temp) = carry[i].carrying_mul_add(3, temp, 0);
                }

                //    m1 m0
                //  *     3
                //  -------
                //    m1 m0

                temp = 0;
                for i in 0..=multiplications / B {
                    (multiply[i], temp) = multiply[i].carrying_mul(3, temp);
                }

                multiplications += 1;

                if multiplications == B * W {
                    for upper_digit in n.iter_mut() {
                        //       d0
                        //  * m1 m0
                        //  + c1 c0
                        // --------
                        // c1 c0 d0

                        (temp, carry[0]) = upper_digit.carrying_mul_add(multiply[0], 0, carry[0]);
                        for i in 1..W {
                            (carry[i - 1], carry[i]) =
                                upper_digit.carrying_mul_add(multiply[i], carry[i - 1], carry[i]);
                        }
                        *upper_digit = temp;
                    }

                    for i in (0..W).rev() {
                        if carry[i] > 0 {
                            for j in 0..=i {
                                n.push_back(carry[j]);
                            }

                            break;
                        }
                    }

                    for i in 0..W {
                        carry[i] = 0;
                        multiply[i] = (i == 0) as u128;
                    }

                    multiplications = 0;
                }

                odd_iterations += 1;
            }

            even_iterations += P;
        }

        for i in (0..W).rev() {
            if carry[i] > 0 {
                for j in 0..=i {
                    n.push_back(carry[j]);
                }

                break;
            }
        }
    }

    (even_iterations, odd_iterations)
}

fn test() {
    for (label, trial, solution) in [
        ("69^420", N(69).pow(420), 19_214),
        ("6969^420", N(6969).pow(420), 39_596),
        ("10^4000 - 1", N(10).pow(4_000) - N(1), 120_353),
        ("10^1_000_000", N(10).pow(1_000_000), 17_805_058),
        (
            "2^34_680_486 + 2^34_526_886",
            N(2).pow(34_680_486) + N(2).pow(34_526_886),
            35_634_191, // Incorrectly reported as 35_596_000
        ),
        (
            "2^34_529_286 + 2^34_526_886",
            N(2).pow(34_529_286) + N(2).pow(34_526_886),
            34_543_869, // Incorrectly reported as 35_596_000
        ),
        (
            "2^100_000_000 * 3^2_000_000",
            N(2).pow(100_000_000) * N(3).pow(2_000_000),
            122_888_563, // Incorrectly reported as 126_888_562
        ),
        (
            "2^100_000_000 * (2^2_000_000 - 1)",
            N(2).pow(100_000_000) * (N(2).pow(2_000_000) - N(1)),
            126_888_563, // Incorrectly reported as 126_888_562
        ),
        /*
        ("10^10_000_000", N(10).pow(10_000_000), 177_725_668),
        (
            "2^1_000_000_000 * 3^2_500_000",
            N(2).pow(1_000_000_000) * N(3).pow(2_500_000),
            1028678056, // Incorrectly reported as 1_033_678_055
        ),
        (
            "2^1_000_000_000 * (2^2_500_000 - 1)",
            N(2).pow(1_000_000_000) * (N(2).pow(2_500_000) - N(1)),
            1_033_678_056, // Incorrectly reported as 1_033_678_055
        ),
        (
            "8^9^9 * 3^10^7",
            N(8).pow(9u64.pow(9) as u32) * N(3).pow(10u64.pow(7) as u32),
            1_276_807_624,
        ),
        */
    ] {
        let n = deque(trial);

        let start = std::time::Instant::now();

        let (even_iterations, odd_iterations) = collatz(n);

        let computation_time = start.elapsed();

        let path_length = even_iterations + odd_iterations + 1;

        assert_eq!(path_length, solution);

        println!(
            "Solved: {label} has path length {path_length} ({:.2}% even steps) in {:.3} seconds",
            even_iterations as f64 / (even_iterations + odd_iterations) as f64 * 1e2,
            computation_time.as_millis() as f64 / 1e3
        );
    }
}
