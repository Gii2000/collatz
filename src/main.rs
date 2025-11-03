#![feature(bigint_helper_methods)]

mod math;

use core::u64;
use num::BigUint;
use std::collections::VecDeque;

#[allow(non_snake_case)]
fn N(n: u64) -> BigUint {
    BigUint::from(n)
}

fn main() {
    // return math::test();

    if true {
        test();

        return;
    }

    let label = "2^100_000_000 - 1";

    let factor_of_2 = 0;

    let n = N(2).pow(100_000_000) - N(1);

    println!("Solving: {label}");

    let start = std::time::Instant::now();

    let (mut even_iterations, odd_iterations) = collatz(n);

    even_iterations += factor_of_2;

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

fn f() {
    let mut n: i128 = 3521;

    loop {
        for i in 0..128 {
            if i % 2 == 0 {
                print!(" ");
            }
            print!("{}", (n >> (127 - i)) & 1);
        }

        println!(
            " {} {}",
            n.count_ones(),
            128 - n.leading_zeros() - n.trailing_zeros()
        );

        if n.count_ones() == 1 {
            break;
        }

        n = (n * 3 + (1 << n.trailing_zeros())) >> 1;
    }
}

fn g() {
    for a in 0..4 {
        for b in 0..4 {
            for c in 0..4 {
                let r = ((a << 2) + b) * 3 + c;

                println!(
                    "{a:02b} {b:02b} <- {c:02b} : {:02b} <- {:02b} {:02b}",
                    r >> 4,
                    r >> 2 & 0x3,
                    r & 0x3
                );
            }
        }
    }
}

fn deque(n: BigUint) -> VecDeque<u128> {
    n.iter_u64_digits()
        .collect::<Vec<_>>()
        .chunks(2)
        .map(|digits| digits[0] as u128 | ((*digits.get(1).unwrap_or(&0) as u128) << 64))
        .collect()
}

fn collatz(n: BigUint) -> (u64, u64) {
    let (mut even, mut odd, _, mut carry, mut leftover) = collatz_rec(deque(n));

    while carry > BigUint::ZERO {
        let mut carry_digits = deque(carry);

        carry_digits.push_front(leftover);

        let (new_even, new_odd, _, new_carry, new_leftover) = collatz_rec(carry_digits);

        even += new_even;
        odd += new_odd;

        carry = new_carry;
        leftover = new_leftover;
    }

    (even + leftover.trailing_zeros() as u64, odd)
}

fn collatz_rec(mut digits: VecDeque<u128>) -> (u64, u64, BigUint, BigUint, u128) {
    if digits.len() <= 4 {
        return collatz_chunk::<false>(digits);
    }

    let split_at = digits.len() / 2;

    let big_len = digits.len() - split_at;

    let big_digits: Vec<u128> = digits.split_off(split_at).into_iter().collect();

    let (even, odd, multiply, carry, leftover) = collatz_rec(digits);

    let big = math::multiply(
        &BigUint::from_slice(unsafe { big_digits.align_to().1 }),
        &multiply,
    ) + carry;

    let mut big_digits = deque(big);

    let carry_digits: Vec<u128> = big_digits
        .split_off(big_len.min(big_digits.len()))
        .into_iter()
        .collect();

    while big_digits.len() < big_len {
        big_digits.push_back(0);
    }

    big_digits.push_front(leftover);

    let (big_even, big_odd, big_multiply, carry, leftover) = collatz_rec(big_digits);

    (
        even + big_even,
        odd + big_odd,
        math::multiply(&multiply, &big_multiply),
        math::multiply(
            &BigUint::from_slice(unsafe { carry_digits.align_to().1 }),
            &big_multiply,
        ) + carry,
        leftover,
    )
}

fn collatz_chunk<const FINAL: bool>(mut n: VecDeque<u128>) -> (u64, u64, BigUint, BigUint, u128) {
    let mut even_iterations = 0;
    let mut odd_iterations = 0;

    let mut multiply_out = N(1);
    let mut carry_out = N(0);

    let mut last_word = 0;

    let mut carry = 0;
    let mut multiply = 1;
    let mut multiplications = 0;

    'a: while let Some(mut digit) = n.pop_front() {
        (digit, carry) = digit.carrying_mul(multiply, carry);

        while digit != 0 {
            if n.len() == 0 && digit.count_ones() <= 1 && (!FINAL || carry == 0) {
                if !FINAL {
                    carry_out = carry_out * multiply + carry;
                    multiply_out *= multiply;
                }

                last_word = digit;

                break 'a;
            }

            odd_iterations += 1;
            let a = digit.carrying_mul(3, 1 << digit.trailing_zeros());

            digit = a.0;

            carry = carry * 3 + a.1;
            multiply *= 3;
            multiplications += 1;

            if multiplications == 80 {
                for upper_digit in n.iter_mut() {
                    (*upper_digit, carry) = upper_digit.carrying_mul(multiply, carry);
                }

                if !FINAL {
                    carry_out = carry_out * multiply + carry;
                    multiply_out *= multiply;
                } else if carry > 0 {
                    n.push_back(carry);
                }

                carry = 0;
                multiply = 1;
                multiplications = 0;
            }
        }

        even_iterations += 128;

        if n.len() == 0 && carry > 0 {
            if !FINAL {
                carry_out = carry_out * multiply + carry;
                multiply_out *= multiply;
            } else {
                n.push_back(carry);

                carry = 0;
                multiply = 1;
                multiplications = 0;
            }
        }
    }

    if last_word == 0 {
        even_iterations -= 128;
    }

    (
        even_iterations,
        odd_iterations,
        multiply_out,
        carry_out,
        last_word,
    )
}

fn test() {
    for (label, n, solution) in [
        ("16", N(16), 5),
        ("3", N(3), 8),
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
        (
            "2^10^8-1",
            N(2).pow(10u64.pow(8) as u32) - N(1),
            1_345_674_069,
        ),
    ] {
        let start = std::time::Instant::now();

        let (even_iterations, odd_iterations) = collatz(n);

        let computation_time = start.elapsed();

        let path_length = even_iterations + odd_iterations + 1;

        println!(
            "Solved: {label} has path length {path_length} ({:.2}% even steps) in {:.3} seconds",
            even_iterations as f64 / (even_iterations + odd_iterations) as f64 * 1e2,
            computation_time.as_millis() as f64 / 1e3
        );

        assert_eq!(path_length, solution);
    }
}
