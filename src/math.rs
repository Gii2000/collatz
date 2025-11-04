pub fn multiply(a: &num::BigUint, b: &num::BigUint) -> num::BigUint {
    (Int::borrow_from_big(a) * Int::borrow_from_big(b)).to_biguint()
}

#[derive(Default, Debug, Clone, PartialEq)]
pub struct Int {
    digits: Vec<u64>,
}

impl Int {
    pub fn new(mut digits: Vec<u64>) -> Int {
        while digits.ends_with(&[0]) {
            digits.pop();
        }

        Int { digits }
    }

    pub fn bits(&self) -> usize {
        self.digits.len() * 64
    }

    pub fn from_chunks(chunks: &[Int], m: usize) -> Int {
        debug_assert!(m.is_multiple_of(64));

        let k = m / 64;

        let mut digits: Vec<u64> = Vec::with_capacity(chunks.len() * k);

        for (i, chunk) in chunks.into_iter().enumerate() {
            let i = i * k;

            let mut carry = false;

            for (j, digit) in chunk.digits.iter().enumerate() {
                while i + j >= digits.len() {
                    digits.push(0);
                }

                (digits[i + j], carry) = digits[i + j].carrying_add(*digit, carry);
            }

            let mut j = chunk.digits.len();

            while carry {
                if i + j >= digits.len() {
                    digits.push(carry as u64);
                    carry = false;
                } else {
                    (digits[i + j], carry) = digits[i + j].carrying_add(0, carry);
                }

                j += 1;
            }
        }

        Int::new(digits)
    }

    pub fn chunks(&self, m: usize) -> Vec<Int> {
        debug_assert!(m.is_multiple_of(64));

        self.digits
            .chunks(m / 64)
            .map(|chunk| Int::new(Vec::from(chunk)))
            .collect()
    }

    pub fn split(mut self, n: usize) -> (Int, Int) {
        debug_assert!(n.is_multiple_of(64));

        let digits = if n / 64 < self.digits.len() {
            self.digits.split_off(n / 64)
        } else {
            Vec::new()
        };

        debug_assert!(digits.len() < n);

        (self, Int::new(digits))
    }

    fn borrow_from_big(n: &num::BigUint) -> &Int {
        unsafe { std::mem::transmute(n) }
    }

    fn as_biguint(&self) -> &num::BigUint {
        unsafe { std::mem::transmute(self) }
    }

    fn to_biguint(mut self) -> num::BigUint {
        while self.digits.ends_with(&[0]) {
            self.digits.pop();
        }

        unsafe { std::mem::transmute(self) }
    }
}

impl From<num::BigUint> for Int {
    fn from(value: num::BigUint) -> Self {
        unsafe { std::mem::transmute(value) }
    }
}

impl From<u64> for Int {
    fn from(value: u64) -> Self {
        Int::new(vec![value])
    }
}

impl core::ops::Mul<&Int> for &Int {
    type Output = Int;

    fn mul(self, rhs: &Int) -> Self::Output {
        if self.digits.len().min(rhs.digits.len()) < 16 * 1024 {
            Int::from(self.as_biguint() * rhs.as_biguint())
        } else {
            mul(&self, rhs)
        }
    }
}

/// Calculates a += b << c mod 2^n + 1
fn add_shift_mod(a: &mut Vec<u64>, b: &[u64], mut c: usize, n: usize) {
    c %= 2 * n;

    debug_assert!(n.is_multiple_of(64));

    let m = n / 64;

    a.resize(m + 1, 0);

    let mut i = 0;
    let mut k = c / 64 % (2 * m);

    let mut shift = 0;
    let mut carry = false;
    let mut final_carry = 0i64;

    if k < m {
        for j in 0..m - k {
            let x = *b.get(j).unwrap_or(&0) << (c % 64) | shift;

            if !c.is_multiple_of(64) {
                shift = *b.get(j).unwrap_or(&0) >> (64 - (c % 64));
            }

            (a[j + k], carry) = a[j + k].carrying_add(x, carry);
        }

        i = m - k;
        k = m;

        final_carry += carry as i64;
    }

    carry = true;

    for j in 0..2 * m - k {
        let x = *b.get(i + j).unwrap_or(&0) << (c % 64) | shift;

        if !c.is_multiple_of(64) {
            shift = *b.get(i + j).unwrap_or(&0) >> (64 - (c % 64));
        }

        (a[j + k - m], carry) = a[j + k - m].carrying_add(!x, carry);
    }

    i += 2 * m - k;

    final_carry -= !carry as i64;

    while i <= b.len() {
        carry = false;

        for j in 0..m {
            if i + j > b.len() && !carry {
                break;
            }

            let x = *b.get(i + j).unwrap_or(&0) << (c % 64) | shift;

            if !c.is_multiple_of(64) {
                shift = *b.get(i + j).unwrap_or(&0) >> (64 - (c % 64));
            }

            (a[j], carry) = a[j].carrying_add(x, carry);
        }

        final_carry += carry as i64;

        i += m;

        if i > b.len() {
            break;
        }

        carry = true;

        for j in 0..m {
            if i + j > b.len() && carry {
                break;
            }

            let x = *b.get(i + j).unwrap_or(&0) << (c % 64) | shift;

            if !c.is_multiple_of(64) {
                shift = *b.get(i + j).unwrap_or(&0) >> (64 - (c % 64));
            }

            (a[j], carry) = a[j].carrying_add(!x, carry);
        }

        final_carry -= !carry as i64;

        i += m;
    }

    adjust_mod(a, final_carry, n);
}

/// Calculates a += b mod 2^n + 1
fn add_mod(a: &mut Vec<u64>, b: &[u64], n: usize) {
    debug_assert!(n.is_multiple_of(64));

    let m = n / 64;

    a.resize(m + 1, 0);

    let mut i = 0;
    let mut final_carry = 0i64;

    while i < b.len() {
        let mut carry = false;

        for j in 0..m {
            if i + j >= b.len() && !carry {
                break;
            }

            let x = *b.get(i + j).unwrap_or(&0);

            unsafe {
                (*a.get_unchecked_mut(j), carry) = a.get_unchecked(j).carrying_add(x, carry);
            }
        }

        final_carry += carry as i64;

        i += m;

        if i >= b.len() {
            break;
        }

        carry = true;

        for j in 0..m {
            if i + j >= b.len() && carry {
                break;
            }

            let x = *b.get(i + j).unwrap_or(&0);

            unsafe {
                (*a.get_unchecked_mut(j), carry) = a.get_unchecked(j).carrying_add(!x, carry);
            }
        }

        final_carry -= !carry as i64;

        i += m;
    }

    adjust_mod(a, final_carry, n);
}

fn adjust_mod(a: &mut Vec<u64>, final_carry: i64, n: usize) {
    let m = n / 64;

    if final_carry < 0 {
        let mut carry = false;

        for i in 0..m {
            (a[i % m], carry) =
                a[i % m].carrying_add(if i == 0 { -final_carry as u64 } else { 0 }, carry);

            if !carry {
                break;
            }
        }

        if carry {
            a[m] = 1;
        }
    } else if final_carry > 0 {
        if !a.iter().all(|d| *d == 0) || final_carry != 1 {
            let mut carry = true;

            for i in 0..m {
                (a[i % m], carry) =
                    a[i % m].carrying_add(!if i == 0 { final_carry as u64 } else { 0 }, carry);

                if carry {
                    break;
                }
            }

            if !carry {
                a[m] = 1;
            }
        }
    }
}

// Calculate a * b mod 2^n + 1
fn mul_mod_2n_1(a: &Int, b: &Int, n: usize) -> Int {
    let mut digits = Vec::new();

    add_mod(&mut digits, &(a * b).digits, n);

    Int::new(digits)
}

fn mul(a: &Int, b: &Int) -> Int {
    // Schönhage–Strassen algorithm

    let n_bits = a.bits() + b.bits();

    #[allow(non_snake_case)]
    let mut D = n_bits.isqrt(); // FFT input size

    if !D.is_power_of_two() {
        D = D.next_power_of_two();
    }

    #[allow(non_snake_case)]
    let M = n_bits.div_ceil(D).div_ceil(64) * 64; // How many bits each coefficient has

    #[allow(non_snake_case)]
    let mut N = 2 * M + D.ilog2() as usize; // How many bits each coefficient has

    if !N.is_power_of_two() {
        N = N.next_power_of_two();
    }

    debug_assert!(M * D >= n_bits);

    let mut a = a.chunks(M);
    let mut b = b.chunks(M);

    while a.len() < D {
        a.push(Int::from(0));
    }

    while b.len() < D {
        b.push(Int::from(0));
    }

    fft_mod::<false>(&mut a, N);
    fft_mod::<false>(&mut b, N);

    let mut c = a
        .into_iter()
        .zip(b.into_iter())
        .map(|(a, b)| mul_mod_2n_1(&a, &b, N))
        .collect::<Vec<_>>();

    fft_mod::<true>(&mut c, N);

    Int::from_chunks(&c, M)
}

// FFT mod 2^n + 1
fn fft_mod<const INVERSE: bool>(
    array: &mut [Int], // Length must be power of 2
    n: usize,
) {
    let d = array.len();
    debug_assert!(d.is_power_of_two());

    bit_reverse_permute(array);

    // Cooley-Tukey butterfly operations
    let mut m = 1;
    while m < d {
        // Root of unity for this stage
        // omega = 2^(N/m) for forward FFT
        // omega^-1 = 2^(2N - N/m) for inverse FFT
        let omega_shift = if INVERSE { 2 * n - n / m } else { n / m };

        for d in (0..d).step_by(2 * m) {
            let mut w_shift = 0; // Set w = 1 = 2^0

            for j in 0..m {
                let u = array[d + j].clone();
                let t = std::mem::replace(&mut array[d + j + m], u);

                add_shift_mod(&mut array[d + j].digits, &t.digits, w_shift, n);
                add_shift_mod(&mut array[d + j + m].digits, &t.digits, w_shift + n, n);

                w_shift = (w_shift + omega_shift) % (2 * n);
                // Note: wraps at 2N because 2^N ≡ -1, so 2^(2N) ≡ 1
            }
        }

        m *= 2;
    }

    if INVERSE {
        // Scale by 1/D
        let inv_d = inv_mod_2n_1(d, n);

        for x in array.iter_mut() {
            *x = mul_mod_2n_1(x, &inv_d, n);
        }
    }
}

fn bit_reverse_permute<T>(array: &mut [T]) {
    let d = array.len();

    debug_assert!(d.is_power_of_two());

    for i in 0..d {
        let j = i.reverse_bits() >> (64 - d.ilog2());

        if i < j {
            array.swap(i, j);
        }
    }
}

// Compute x^-1 mod 2^n + 1
fn inv_mod_2n_1(x: usize, n: usize) -> Int {
    debug_assert!(x.is_power_of_two());

    let m = (num::BigUint::from(1u64) << n) + num::BigUint::from(1u64);

    let ans = &m - &m / x;

    Int::from(ans)
}
