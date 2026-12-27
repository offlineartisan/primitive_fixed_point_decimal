use core::mem::MaybeUninit;
use div_pow10::bit128;

use crate::fpdec_inner::{dump_single, FpdecInner, DECIMAL_PAIRS};
use crate::Rounding;

impl FpdecInner for i128 {
    const MAX: Self = Self::MAX;
    const MIN: Self = Self::MIN;
    const TEN: Self = 10;
    const HUNDRED: Self = 100;
    const MAX_POWERS: Self = 10_i128.pow(Self::DIGITS);
    const DIGITS: u32 = Self::MAX.ilog10();
    const NEG_MIN_STR: &'static str = "170141183460469231731687303715884105728";

    type Unsigned = u128;
    fn unsigned_abs(self) -> Self::Unsigned {
        self.unsigned_abs()
    }

    // Since we have our own calc_mul_div(), so we do not need these.
    type Wider = i128;
    fn as_wider(self) -> Self::Wider {
        unreachable!()
    }
    fn from_wider(_: Self::Wider) -> Option<Self> {
        unreachable!()
    }

    fn get_exp(i: usize) -> Option<Self> {
        const ALL_EXPS: [i128; 39] = [
            1,
            10_i128.pow(1),
            10_i128.pow(2),
            10_i128.pow(3),
            10_i128.pow(4),
            10_i128.pow(5),
            10_i128.pow(6),
            10_i128.pow(7),
            10_i128.pow(8),
            10_i128.pow(9),
            10_i128.pow(10),
            10_i128.pow(11),
            10_i128.pow(12),
            10_i128.pow(13),
            10_i128.pow(14),
            10_i128.pow(15),
            10_i128.pow(16),
            10_i128.pow(17),
            10_i128.pow(18),
            10_i128.pow(19),
            10_i128.pow(20),
            10_i128.pow(21),
            10_i128.pow(22),
            10_i128.pow(23),
            10_i128.pow(24),
            10_i128.pow(25),
            10_i128.pow(26),
            10_i128.pow(27),
            10_i128.pow(28),
            10_i128.pow(29),
            10_i128.pow(30),
            10_i128.pow(31),
            10_i128.pow(32),
            10_i128.pow(33),
            10_i128.pow(34),
            10_i128.pow(35),
            10_i128.pow(36),
            10_i128.pow(37),
            10_i128.pow(38),
        ];

        ALL_EXPS.get(i).copied()
    }

    fn calc_mul_div(self, b: Self, c: Self, rounding: Rounding) -> Option<Self> {
        // happy path, no overflow
        if let Some(r) = self.checked_mul(b) {
            return r.rounding_div(c, rounding);
        }

        // normal path
        let uc = c.unsigned_abs();
        if uc == 0 {
            return None;
        }

        // (mhigh, mlow) = |self| * |b|
        let (mhigh, mlow) = mul2(self.unsigned_abs(), b.unsigned_abs());

        // Early overflow reject: |self * b| / |c| cannot exceed 2^127.
        if mhigh > (uc >> 1) {
            return None;
        }

        let (q, r) = div_rem_256_by_128(mhigh, mlow, uc)?;
        let is_neg = (self ^ b ^ c) < 0;
        let q = round_unsigned_quot(q, r, uc, is_neg, rounding)?;

        let limit = (i128::MAX as u128) + (is_neg as u128);
        if q > limit {
            return None;
        }
        let iq = q as i128;
        Some(if is_neg { iq.wrapping_neg() } else { iq })
    }

    #[inline]
    fn calc_mul_div_exp(self, b: Self, i: usize, rounding: Rounding) -> Option<Self> {
        let exp = Self::get_exp(i)?;

        let ua = self.unsigned_abs();
        let ub = b.unsigned_abs();

        let is_pos = self ^ b >= 0;

        #[rustfmt::skip]
        let extra = match rounding {
            Rounding::TowardsZero => 0,
            Rounding::AwayFromZero => exp - 1,
            Rounding::Round => exp / 2, // exp is even
            Rounding::Floor => if is_pos { 0 } else { exp - 1 },
            Rounding::Ceiling => if is_pos { exp - 1 } else { 0 },
        } as u128;

        let uq = if ua.leading_zeros() + ub.leading_zeros() >= 128 + 3 {
            // happy path, (self * b + extra) is not overflow 128-bit
            let divident = ua * ub + extra;

            // SAFETY:
            //   i != 0, checked in checked_mul_ext() outside
            //   i <= 38, checked by get_exp() before
            //   divident < 2^127, checked by leading_zeros() before
            unsafe { bit128::unchecked_div_single_r1b(divident, i as u32) }
        } else {
            // use double-128-bit
            let (q, _) = bit128::mul_div(ua, ub, extra, i as u32)?;

            // check overflow
            if q > (i128::MAX as u128 + (!is_pos as u128)) {
                return None;
            }
            q
        };

        let iq = uq as i128;
        Some(if is_pos { iq } else { iq.wrapping_neg() })
    }

    fn rounding_div(self, b: Self, rounding: Rounding) -> Option<Self> {
        // try 64-bit first, which is much faster
        if let Ok(a64) = i64::try_from(self) {
            if let Ok(b64) = i64::try_from(b) {
                // may be overflow if: MIN / -1
                if let Some(q) = a64.rounding_div(b64, rounding) {
                    return Some(q as i128);
                }
            }
        }
        self.do_rounding_div(b, rounding)
    }
}

impl FpdecInner for u128 {
    const MAX: Self = Self::MAX;
    const MIN: Self = Self::MIN;
    const TEN: Self = 10;
    const HUNDRED: Self = 100;
    const MAX_POWERS: Self = 10_u128.pow(Self::DIGITS);
    const DIGITS: u32 = Self::MAX.ilog10();

    #[doc(hidden)]
    const NEG_MIN_STR: &'static str = "unreachable";

    type Unsigned = Self;
    fn unsigned_abs(self) -> Self::Unsigned {
        self
    }

    // Since we have our own calc_mul_div(), so we do not need these.
    type Wider = i128;
    fn as_wider(self) -> Self::Wider {
        unreachable!()
    }
    fn from_wider(_: Self::Wider) -> Option<Self> {
        unreachable!()
    }

    fn get_exp(i: usize) -> Option<Self> {
        const ALL_EXPS: [u128; 39] = [
            1,
            10_u128.pow(1),
            10_u128.pow(2),
            10_u128.pow(3),
            10_u128.pow(4),
            10_u128.pow(5),
            10_u128.pow(6),
            10_u128.pow(7),
            10_u128.pow(8),
            10_u128.pow(9),
            10_u128.pow(10),
            10_u128.pow(11),
            10_u128.pow(12),
            10_u128.pow(13),
            10_u128.pow(14),
            10_u128.pow(15),
            10_u128.pow(16),
            10_u128.pow(17),
            10_u128.pow(18),
            10_u128.pow(19),
            10_u128.pow(20),
            10_u128.pow(21),
            10_u128.pow(22),
            10_u128.pow(23),
            10_u128.pow(24),
            10_u128.pow(25),
            10_u128.pow(26),
            10_u128.pow(27),
            10_u128.pow(28),
            10_u128.pow(29),
            10_u128.pow(30),
            10_u128.pow(31),
            10_u128.pow(32),
            10_u128.pow(33),
            10_u128.pow(34),
            10_u128.pow(35),
            10_u128.pow(36),
            10_u128.pow(37),
            10_u128.pow(38),
        ];

        ALL_EXPS.get(i).copied()
    }

    fn calc_mul_div(self, b: Self, c: Self, rounding: Rounding) -> Option<Self> {
        // happy path, no overflow
        if let Some(r) = self.checked_mul(b) {
            return r.rounding_div(c, rounding);
        }

        // normal path
        // (mhigh, mlow) = a * b
        let (mhigh, mlow) = mul2(self, b);

        // (q, r) = (mhigh, mlow) / c
        let (q, r) = div_rem_256_by_128(mhigh, mlow, c)?;
        round_unsigned_quot(q, r, c, false, rounding)
    }

    fn calc_mul_div_exp(self, b: Self, i: usize, rounding: Rounding) -> Option<Self> {
        let exp = Self::get_exp(i)?;

        let extra = match rounding {
            Rounding::Floor | Rounding::TowardsZero => 0,
            Rounding::Ceiling | Rounding::AwayFromZero => exp - 1,
            Rounding::Round => exp / 2, // exp is even
        };

        if self.leading_zeros() + b.leading_zeros() >= 128 + 3 {
            // happy path, (self * b + extra) is not overflow
            let divident = self * b + extra;

            // SAFETY:
            //   i != 0, checked in checked_mul_ext() outside
            //   i <= 38, checked by get_exp() before
            //   divident < 2^127, checked by leading_zeros() before
            unsafe { Some(bit128::unchecked_div_single_r1b(divident, i as u32)) }
        } else {
            bit128::mul_div(self, b, extra as u128, i as u32).map(|(q, _r)| q)
        }
    }

    fn rounding_div(self, b: Self, rounding: Rounding) -> Option<Self> {
        // try 64-bit first, which is much faster
        if let Ok(a64) = u64::try_from(self) {
            if let Ok(b64) = u64::try_from(b) {
                return a64.rounding_div(b64, rounding).map(|x| x as u128);
            }
        }
        self.do_rounding_div(b, rounding)
    }

    #[inline]
    fn div_rem_exp(self, i: usize) -> Option<(Self, Self, Self)> {
        if i == 0 {
            return Some((self, 0, 1));
        }
        let exp = Self::get_exp(i)?;
        // SAFETY: i != 0 checked above; i <= 38 checked by get_exp().
        let q = unsafe { bit128::unchecked_div_single(self, i as u32) };
        Some((q, self - q * exp, exp))
    }

    #[inline]
    fn strip_trailing_zeros(self) -> (Self, usize) {
        strip_trailing_zeros_u128(self)
    }

    #[inline]
    fn dump_digits(self, buf: &mut [MaybeUninit<u8>]) -> usize {
        dump_single_u128(self, buf)
    }
}

#[inline(always)]
fn round_unsigned_quot(
    q: u128,
    r: u128,
    d: u128,
    is_neg: bool,
    rounding: Rounding,
) -> Option<u128> {
    if r == 0 {
        return Some(q);
    }
    let inc = match rounding {
        Rounding::TowardsZero => false,
        Rounding::AwayFromZero => true,
        Rounding::Floor => is_neg,
        Rounding::Ceiling => !is_neg,
        Rounding::Round => r >= d - r,
    };
    if inc {
        q.checked_add(1)
    } else {
        Some(q)
    }
}

// calculate: a * b = (mhigh,mlow)
const fn mul2(a: u128, b: u128) -> (u128, u128) {
    let (ahigh, alow) = (a >> 64, a & u64::MAX as u128);
    let (bhigh, blow) = (b >> 64, b & u64::MAX as u128);

    let (mid, carry1) = (alow * bhigh).overflowing_add(ahigh * blow);
    let (mlow, carry2) = (alow * blow).overflowing_add(mid << 64);
    let mhigh = ahigh * bhigh + (mid >> 64) + ((carry1 as u128) << 64) + carry2 as u128;
    (mhigh, mlow)
}

// Initial 10-bit reciprocal seed table for Moller & Granlund (2011) Algorithm 3.
const RECIPROCAL_V0_TAB: [u16; 256] = {
    let mut tab = [0u16; 256];
    let mut i = 0;
    while i < 256 {
        let d9 = (256 + i) as u32;
        tab[i] = (((1u32 << 19) - 3 * (1u32 << 8)) / d9) as u16;
        i += 1;
    }
    tab
};

// Moller & Granlund (2011) Algorithm 3:
// Given normalized d >= 2^63, return exact v = floor((2^128 - 1) / d) - 2^64.
#[inline]
fn reciprocal_2by1(d: u64) -> u64 {
    debug_assert!(d >= (1u64 << 63));
    let d0 = d & 1;
    let d9 = ((d >> 55) as usize) & 0xff;
    let d40 = (d >> 24) + 1;
    let d63 = (d >> 1) + d0;
    let v0 = RECIPROCAL_V0_TAB[d9] as u64;
    let v1 = (v0 << 11) - ((v0 * v0 * d40) >> 40) - 1;
    let v2 = (v1 << 13) + ((v1 * ((1u64 << 60) - v1 * d40)) >> 47);
    let e = 0u64
        .wrapping_sub(v2.wrapping_mul(d63))
        .wrapping_add((v2 >> 1) * d0);
    let v3 = (((v2 as u128) << 31) + (((v2 as u128) * (e as u128)) >> 65)) as u64;
    let p = ((d as u128) << 64).wrapping_add((v3 as u128) * (d as u128));
    v3 + ((!p >= d as u128) as u64)
}

// Moller & Granlund (2011) Algorithm 6:
// Given normalized (d1, d0) with d1 >= 2^63, return exact
// v = floor((2^192 - 1) / (d1 * 2^64 + d0)) - 2^64.
#[inline]
fn reciprocal_3by2(d1: u64, d0: u64) -> u64 {
    debug_assert!(d1 >= (1u64 << 63));
    let mut v = reciprocal_2by1(d1);
    let mut p = d1.wrapping_mul(v);
    p = p.wrapping_add(d0);
    if p < d0 {
        v = v.wrapping_sub(1);
        if p >= d1 {
            v = v.wrapping_sub(1);
            p = p.wrapping_sub(d1);
        }
        p = p.wrapping_sub(d1);
    }
    let t = (v as u128) * (d0 as u128);
    let t1 = (t >> 64) as u64;
    let t0 = t as u64;
    p = p.wrapping_add(t1);
    if p < t1 {
        v = v.wrapping_sub(1);
        if (p, t0) >= (d1, d0) {
            v = v.wrapping_sub(1);
        }
    }
    v
}

// Moller & Granlund (2011) Algorithm 5:
// Given d1 >= 2^63, (u2, u1) < (d1, d0), and v = reciprocal_3by2(d1, d0),
// return exact (q, r1, r0) such that (u2, u1, u0) = q * (d1, d0) + (r1, r0).
#[inline(always)]
fn div_3by2(u2: u64, u1: u64, u0: u64, d1: u64, d0: u64, v: u64) -> (u64, u64, u64) {
    debug_assert!(d1 >= (1u64 << 63) && (u2, u1) < (d1, d0));
    let d = ((d1 as u128) << 64) | (d0 as u128);
    let q = (v as u128) * (u2 as u128) + (((u2 as u128) << 64) | (u1 as u128));
    let mut q1 = (q >> 64) as u64;
    let q0 = q as u64;
    let mut r1 = u1.wrapping_sub(q1.wrapping_mul(d1));
    let t = (d0 as u128) * (q1 as u128);
    let mut r = (((r1 as u128) << 64) | (u0 as u128))
        .wrapping_sub(t)
        .wrapping_sub(d);
    q1 = q1.wrapping_add(1);
    r1 = (r >> 64) as u64;
    if r1 >= q0 {
        q1 = q1.wrapping_sub(1);
        r = r.wrapping_add(d);
    }
    if r >= d {
        q1 = q1.wrapping_add(1);
        r = r.wrapping_sub(d);
    }
    (q1, (r >> 64) as u64, r as u64)
}

// Exact fused 128-bit unsigned division and remainder for non-zero divisor d.
#[inline]
fn div_rem_u128(n: u128, d: u128) -> (u128, u128) {
    debug_assert!(d != 0);
    if n < d {
        return (0, n);
    }
    if d >= (1u128 << 127) {
        // d <= n < 2^128 and d >= 2^127 => quotient is 1.
        return (1, n - d);
    }
    let q = n / d;
    (q, n - q * d)
}

// Single-limb 3-by-2 normalized division: given d1 >= 2^63 and (u2, u1) < (d1, d0),
// return exact (q, rem) such that (u2, u1, u0) = q * (d1, d0) + rem, 0 <= rem < dn.
#[inline]
fn div_rem_3by2_single(u2: u64, u1: u64, u0: u64, d1: u64, d0: u64) -> (u64, u128) {
    debug_assert!(d1 >= (1u64 << 63) && (u2, u1) < (d1, d0));
    let dn = ((d1 as u128) << 64) | (d0 as u128);
    if u2 == d1 {
        let v = reciprocal_3by2(d1, d0);
        let (q, r1, r0) = div_3by2(u2, u1, u0, d1, d0, v);
        return (q, ((r1 as u128) << 64) | (r0 as u128));
    }
    let top = ((u2 as u128) << 64) | (u1 as u128);
    let d1_128 = d1 as u128;
    let mut q = (top / d1_128) as u64;
    let r1 = (top - (q as u128) * d1_128) as u64;
    let t = (q as u128) * (d0 as u128);
    let (mut r, borrow) = (((r1 as u128) << 64) | (u0 as u128)).overflowing_sub(t);
    if borrow {
        q -= 1;
        let (r2, carry) = r.overflowing_add(dn);
        r = r2;
        if !carry {
            q -= 1;
            r = r.wrapping_add(dn);
        }
    }
    (q, r)
}

// Exact 256-by-128 unsigned division returning (quotient, remainder).
// Returns None if d == 0 or quotient overflows u128 (hi >= d).
#[inline]
fn div_rem_256_by_128(hi: u128, lo: u128, d: u128) -> Option<(u128, u128)> {
    if hi >= d {
        return None;
    }
    if hi == 0 {
        return Some(div_rem_u128(lo, d));
    }
    if d <= u64::MAX as u128 {
        // Two 128-by-64 divisions; each quotient is guaranteed < 2^64 since hi < d and r1 < d.
        let n1 = (hi << 64) | (lo >> 64);
        let q1 = n1 / d;
        let r1 = n1 - q1 * d;
        let n0 = (r1 << 64) | (lo & u64::MAX as u128);
        let q0 = n0 / d;
        let r0 = n0 - q0 * d;
        Some(((q1 << 64) | q0, r0))
    } else {
        let s = d.leading_zeros();
        let dn = d << s;
        let d1 = (dn >> 64) as u64;
        let d0 = dn as u64;
        let (n_hi, n_lo) = if s == 0 {
            (hi, lo)
        } else {
            ((hi << s) | (lo >> (128 - s)), lo << s)
        };
        let n3 = (n_hi >> 64) as u64;
        let n2 = n_hi as u64;
        let n1 = (n_lo >> 64) as u64;
        let n0 = n_lo as u64;
        // Fast path when quotient fits in 64 bits: (n3, n2, n1) < (0, d1, d0).
        if n3 == 0 && (n2, n1) < (d1, d0) {
            let (q0, rem) = div_rem_3by2_single(n2, n1, n0, d1, d0);
            return Some((q0 as u128, rem >> s));
        }
        let v = reciprocal_3by2(d1, d0);
        let (q1, r1, r0) = div_3by2(n3, n2, n1, d1, d0, v);
        let (q0, f1, f0) = div_3by2(r1, r0, n0, d1, d0, v);
        let rem = (((f1 as u128) << 64) | (f0 as u128)) >> s;
        Some((((q1 as u128) << 64) | (q0 as u128), rem))
    }
}

#[inline]
fn strip_trailing_zeros_u64(mut n: u64) -> (u64, usize) {
    let q = n / 10;
    if n - q * 10 != 0 {
        return (n, 0);
    }
    n = q;
    let mut zeros = 1;
    loop {
        let q4 = n / 10_000;
        if n - q4 * 10_000 != 0 {
            break;
        }
        n = q4;
        zeros += 4;
    }
    let q2 = n / 100;
    if n - q2 * 100 == 0 {
        n = q2;
        zeros += 2;
    }
    let q1 = n / 10;
    if n - q1 * 10 == 0 {
        n = q1;
        zeros += 1;
    }
    (n, zeros)
}

#[inline]
fn strip_trailing_zeros_u128(mut n: u128) -> (u128, usize) {
    if n <= u64::MAX as u128 {
        let (n64, z) = strip_trailing_zeros_u64(n as u64);
        return (n64 as u128, z);
    }
    // Fast reject: n is divisible by 10 iff n is even and (lo + hi) % 5 == 0 (since 2^64 == 1 mod 5).
    if (n & 1) != 0 {
        return (n, 0);
    }
    let rem5 = ((n as u64) % 5) + (((n >> 64) as u64) % 5);
    if rem5 != 0 && rem5 != 5 {
        return (n, 0);
    }

    const POW19: u128 = 10_000_000_000_000_000_000;
    let mut zeros = 0;
    while n > u64::MAX as u128 {
        // SAFETY: 19 is in 1..=38.
        let q = unsafe { bit128::unchecked_div_single(n, 19) };
        if n - q * POW19 == 0 {
            n = q;
            zeros += 19;
        } else {
            // Remaining trailing zeros are strictly < 19.
            let q8 = unsafe { bit128::unchecked_div_single(n, 8) };
            if n - q8 * 100_000_000 == 0 {
                n = q8;
                zeros += 8;
                if n > u64::MAX as u128 {
                    let q8b = unsafe { bit128::unchecked_div_single(n, 8) };
                    if n - q8b * 100_000_000 == 0 {
                        n = q8b;
                        zeros += 8;
                    }
                }
            }
            if n > u64::MAX as u128 {
                let q4 = unsafe { bit128::unchecked_div_single(n, 4) };
                if n - q4 * 10_000 == 0 {
                    n = q4;
                    zeros += 4;
                }
                let q2 = unsafe { bit128::unchecked_div_single(n, 2) };
                if n - q2 * 100 == 0 {
                    n = q2;
                    zeros += 2;
                }
                let q1 = unsafe { bit128::unchecked_div_single(n, 1) };
                if n - q1 * 10 == 0 {
                    n = q1;
                    zeros += 1;
                }
                return (n, zeros);
            }
            break;
        }
    }
    let (n64, z) = strip_trailing_zeros_u64(n as u64);
    (n64 as u128, zeros + z)
}

#[inline]
fn dump_u64_fixed_19(mut n: u64, buf: &mut [MaybeUninit<u8>]) -> usize {
    let mut offset = buf.len();
    for _ in 0..9 {
        offset -= 2;
        let pair = (n % 100) as usize;
        n /= 100;
        buf[offset].write(DECIMAL_PAIRS[pair * 2]);
        buf[offset + 1].write(DECIMAL_PAIRS[pair * 2 + 1]);
    }
    offset -= 1;
    buf[offset].write(b'0' + n as u8);
    offset
}

fn dump_single_u128(n: u128, buf: &mut [MaybeUninit<u8>]) -> usize {
    if n <= u64::MAX as u128 {
        return dump_single(n as u64, buf);
    }

    const POW19: u128 = 10_000_000_000_000_000_000;
    // SAFETY: 19 is in 1..=38.
    let q = unsafe { bit128::unchecked_div_single(n, 19) };
    let rem = (n - q * POW19) as u64;
    let mut offset = dump_u64_fixed_19(rem, buf);

    if q <= u64::MAX as u128 {
        dump_single(q as u64, &mut buf[..offset])
    } else {
        // q is in [2^64, floor(u128::MAX / 10^19)] = [1.84e19, 3.40e19], so q / 10^19 is 1, 2, or 3.
        let (q2, rem2) = if q >= 3 * POW19 {
            (3u8, (q - 3 * POW19) as u64)
        } else if q >= 2 * POW19 {
            (2u8, (q - 2 * POW19) as u64)
        } else {
            (1u8, (q - POW19) as u64)
        };
        offset = dump_u64_fixed_19(rem2, &mut buf[..offset]);
        offset -= 1;
        buf[offset].write(b'0' + q2);
        offset
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn check_calc_mul_div(a: i128, b: i128, c: i128) {
        // calc
        let Some(q) = a.calc_mul_div(b, c, Rounding::TowardsZero) else {
            return;
        };

        if q != 0 {
            assert_eq!(q >= 0, (a ^ b ^ c) >= 0);
        }

        let (x1, x2) = mul2(a.unsigned_abs(), b.unsigned_abs());
        let (y1, y2) = mul2(c.unsigned_abs(), q.unsigned_abs());

        let remain = if x1 == y1 {
            assert!(x2 >= y2);
            x2 - y2
        } else {
            assert!(x1 - 1 == y1);
            assert!(x2 < y2);
            u128::MAX - y2 + x2 + 1
        };

        assert!(remain < c.unsigned_abs());
    }

    fn check_calc_mul_div_signs(a: i128, b: i128, c: i128) {
        check_calc_mul_div(a, b, c);
        check_calc_mul_div(-a, b, c);
        check_calc_mul_div(a, b, -c);
        check_calc_mul_div(-a, b, -c);
    }

    #[test]
    fn test_mul_div_some() {
        check_calc_mul_div_signs(120, 7, 14);
        check_calc_mul_div_signs(120, 7, 17);
    }
    #[test]
    fn test_mul_div_big() { // TODO
    }
    #[test]
    fn test_mul_div_list() {
        let nums = [
            4,
            101,
            256,
            9999999,
            10000000,
            100000003,
            i32::MAX as i128,
            i32::MAX as i128 + 1,
            i32::MAX as i128 + 2,
            i32::MAX as i128 * 2 + 7,
            i64::MAX as i128,
            i64::MAX as i128 + 1,
            i64::MAX as i128 + 2,
            i64::MAX as i128 * 2 + 7,
            i128::MAX / 127,
            i128::MAX / 2,
            i128::MAX - 3,
            i128::MAX,
        ];
        let num2 = [
            1,
            3,
            7,
            10,
            100,
            10000,
            9999999,
            i32::MAX as i128,
            i64::MAX as i128,
        ];
        for a in nums {
            for c in nums {
                check_calc_mul_div_signs(a, a, c);
                check_calc_mul_div_signs(a, c, c);
                check_calc_mul_div_signs(a, c, a);
                for rat in num2 {
                    check_calc_mul_div_signs(a, a - rat, c - rat);
                    check_calc_mul_div_signs(a, a - rat, c / rat);
                    check_calc_mul_div_signs(a, a / rat, c / rat);
                    check_calc_mul_div_signs(a, a / rat, c - rat);

                    check_calc_mul_div_signs(a, c - rat, c - rat);
                    check_calc_mul_div_signs(a, c - rat, c / rat);
                    check_calc_mul_div_signs(a, c / rat, c / rat);
                    check_calc_mul_div_signs(a, c / rat, c - rat);

                    check_calc_mul_div_signs(a, c - rat, a - rat);
                    check_calc_mul_div_signs(a, c - rat, a / rat);
                    check_calc_mul_div_signs(a, c / rat, a / rat);
                    check_calc_mul_div_signs(a, c / rat, a - rat);
                }
            }
        }
    }

    // --- unsigned

    fn check_calc_mul_div_unsigned(a: u128, b: u128, c: u128) {
        // calc
        let Some(q) = a.calc_mul_div(b, c, Rounding::Floor) else {
            return;
        };

        let (x1, x2) = mul2(a, b);
        let (y1, y2) = mul2(c, q);

        let remain = if x1 == y1 {
            assert!(x2 >= y2);
            x2 - y2
        } else {
            assert!(x1 - 1 == y1);
            assert!(x2 < y2);
            u128::MAX - y2 + x2 + 1
        };
        assert!(remain < c);
    }

    #[test]
    fn test_mul_div_list_unsigned() {
        let nums = [
            4,
            101,
            256,
            9999999,
            10000000,
            100000003,
            u32::MAX as u128,
            u32::MAX as u128 + 1,
            u32::MAX as u128 + 2,
            u32::MAX as u128 * 2 + 7,
            u64::MAX as u128,
            u64::MAX as u128 + 1,
            u64::MAX as u128 + 2,
            u64::MAX as u128 * 2 + 7,
            u128::MAX / 127,
            u128::MAX / 2,
            u128::MAX - 3,
            u128::MAX,
        ];
        let num2 = [
            1,
            3,
            7,
            10,
            100,
            10000,
            9999999,
            u32::MAX as u128,
            u64::MAX as u128,
        ];
        for a in nums {
            for c in nums {
                check_calc_mul_div_unsigned(a, a, c);
                check_calc_mul_div_unsigned(a, c, c);
                check_calc_mul_div_unsigned(a, c, a);
                for rat in num2 {
                    let a2 = a.wrapping_sub(rat);
                    let c2 = c.wrapping_sub(rat);
                    check_calc_mul_div_unsigned(a, a2, c2);
                    check_calc_mul_div_unsigned(a, a2, c / rat);
                    check_calc_mul_div_unsigned(a, a / rat, c / rat);
                    check_calc_mul_div_unsigned(a, a / rat, c2);

                    check_calc_mul_div_unsigned(a, c2, c2);
                    check_calc_mul_div_unsigned(a, c2, c / rat);
                    check_calc_mul_div_unsigned(a, c / rat, c / rat);
                    check_calc_mul_div_unsigned(a, c / rat, c2);

                    check_calc_mul_div_unsigned(a, c2, a2);
                    check_calc_mul_div_unsigned(a, c2, a / rat);
                    check_calc_mul_div_unsigned(a, c / rat, a / rat);
                    check_calc_mul_div_unsigned(a, c / rat, a2);
                }
            }
        }
    }

    fn do_test_calc_mul_div(a: u128, b: u128, exp: u128, iexp: usize) {
        let q1 = a.calc_mul_div(b, exp, Rounding::Floor);
        let q2 = a.calc_mul_div_exp(b, iexp, Rounding::Floor);
        assert_eq!(q1, q2);
        let q1 = a.calc_mul_div(b, exp, Rounding::Ceiling);
        let q2 = a.calc_mul_div_exp(b, iexp, Rounding::Ceiling);
        assert_eq!(q1, q2);
        let q1 = a.calc_mul_div(b, exp, Rounding::Round);
        let q2 = a.calc_mul_div_exp(b, iexp, Rounding::Round);
        assert_eq!(q1, q2);
    }

    fn do_test_calc_mul_div_signed(a: i128, b: i128, exp: i128, iexp: usize) {
        // +-
        let q1 = a.calc_mul_div(b, exp, Rounding::Floor);
        let q2 = a.calc_mul_div_exp(b, iexp, Rounding::Floor);
        assert_eq!(q1, q2);
        let q1 = a.calc_mul_div(b, exp, Rounding::Ceiling);
        let q2 = a.calc_mul_div_exp(b, iexp, Rounding::Ceiling);
        assert_eq!(q1, q2);
        let q1 = a.calc_mul_div(b, exp, Rounding::Round);
        let q2 = a.calc_mul_div_exp(b, iexp, Rounding::Round);
        assert_eq!(q1, q2);

        // --
        let a = -a;
        let q1 = a.calc_mul_div(b, exp, Rounding::Floor);
        let q2 = a.calc_mul_div_exp(b, iexp, Rounding::Floor);
        assert_eq!(q1, q2);
        let q1 = a.calc_mul_div(b, exp, Rounding::Ceiling);
        let q2 = a.calc_mul_div_exp(b, iexp, Rounding::Ceiling);
        assert_eq!(q1, q2);
        let q1 = a.calc_mul_div(b, exp, Rounding::Round);
        let q2 = a.calc_mul_div_exp(b, iexp, Rounding::Round);
        assert_eq!(q1, q2);

        // ++
        let b = b.wrapping_neg();
        let q1 = a.calc_mul_div(b, exp, Rounding::Floor);
        let q2 = a.calc_mul_div_exp(b, iexp, Rounding::Floor);
        assert_eq!(q1, q2);
        let q1 = a.calc_mul_div(b, exp, Rounding::Ceiling);
        let q2 = a.calc_mul_div_exp(b, iexp, Rounding::Ceiling);
        assert_eq!(q1, q2);
        let q1 = a.calc_mul_div(b, exp, Rounding::Round);
        let q2 = a.calc_mul_div_exp(b, iexp, Rounding::Round);
        assert_eq!(q1, q2);
    }

    #[test]
    fn test_calc_mul_div() {
        for iexp in 1..39 {
            let exp = 10_u128.pow(iexp);

            for i in 0..iexp {
                let a = exp - i as u128;

                // enlarge this range for more test
                for j in 0..1000 {
                    let b = u128::MAX - j * 113;
                    do_test_calc_mul_div(a, b, exp, iexp as usize);
                }
                for j in 0..1000 {
                    let b = u128::MAX - j * 11113;
                    do_test_calc_mul_div(a, b, exp, iexp as usize);
                }

                // small values
                for j in 0..1000 {
                    let b = u64::MAX as u128 - j * 113;
                    do_test_calc_mul_div(a, b, exp, iexp as usize);
                }
            }

            // signed
            let exp = 10_i128.pow(iexp);

            for i in 0..iexp {
                let a = exp - i as i128;

                // enlarge this range for more test
                for j in 0..1000 {
                    let b = i128::MIN + j * 113 + 1;
                    do_test_calc_mul_div_signed(a, b, exp, iexp as usize);
                }
                for j in 0..1000 {
                    let b = i128::MIN + j * 111113 + 1;
                    do_test_calc_mul_div_signed(a, b, exp, iexp as usize);
                }

                // small values
                for j in 0..1000 {
                    let b = i64::MIN as i128 + j * 113;
                    do_test_calc_mul_div_signed(a, b, exp, iexp as usize);
                }
            }
        }
    }

    // Independent bit-by-bit 256-by-128 reference division oracle.
    fn ref_div_rem_256_by_128(hi: u128, lo: u128, d: u128) -> Option<(u128, u128)> {
        if d == 0 || hi >= d {
            return None;
        }
        let mut q = 0u128;
        let mut r = hi;
        for i in (0..128).rev() {
            let bit = (lo >> i) & 1;
            let carry = r >> 127;
            r = (r << 1) | bit;
            if carry != 0 || r >= d {
                r = r.wrapping_sub(d);
                q |= 1u128 << i;
            }
        }
        Some((q, r))
    }

    fn ref_u128_calc_mul_div(a: u128, b: u128, c: u128, rounding: Rounding) -> Option<u128> {
        let (hi, lo) = mul2(a, b);
        let (q, r) = ref_div_rem_256_by_128(hi, lo, c)?;
        if r == 0 {
            return Some(q);
        }
        let inc = match rounding {
            Rounding::Floor | Rounding::TowardsZero => false,
            Rounding::Ceiling | Rounding::AwayFromZero => true,
            Rounding::Round => r >= c - r,
        };
        if inc {
            q.checked_add(1)
        } else {
            Some(q)
        }
    }

    fn ref_i128_calc_mul_div(a: i128, b: i128, c: i128, rounding: Rounding) -> Option<i128> {
        if c == 0 {
            return None;
        }
        let (hi, lo) = mul2(a.unsigned_abs(), b.unsigned_abs());
        let uc = c.unsigned_abs();
        let (q, r) = ref_div_rem_256_by_128(hi, lo, uc)?;
        let is_neg = (a ^ b ^ c) < 0;
        let inc = if r == 0 {
            false
        } else {
            match rounding {
                Rounding::TowardsZero => false,
                Rounding::AwayFromZero => true,
                Rounding::Floor => is_neg,
                Rounding::Ceiling => !is_neg,
                Rounding::Round => r >= uc - r,
            }
        };
        let q = q.checked_add(inc as u128)?;
        if is_neg {
            if q > (i128::MAX as u128) + 1 {
                return None;
            }
            Some((q as i128).wrapping_neg())
        } else {
            i128::try_from(q).ok()
        }
    }

    const ALL_ROUNDINGS: [Rounding; 5] = [
        Rounding::Round,
        Rounding::Floor,
        Rounding::Ceiling,
        Rounding::TowardsZero,
        Rounding::AwayFromZero,
    ];

    struct SplitMix64(u64);
    impl SplitMix64 {
        fn next_u64(&mut self) -> u64 {
            self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
            let mut z = self.0;
            z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
            z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
            z ^ (z >> 31)
        }
        fn next_u128(&mut self) -> u128 {
            ((self.next_u64() as u128) << 64) | (self.next_u64() as u128)
        }
    }

    #[test]
    fn test_div_rem_256_by_128_boundaries_and_fuzz() {
        let divisors: &[u128] = &[
            0,
            1,
            2,
            3,
            10,
            (1u128 << 32) - 1,
            1u128 << 32,
            (1u128 << 63) - 1,
            1u128 << 63,
            (1u128 << 63) + 1,
            u64::MAX as u128 - 1,
            u64::MAX as u128,
            u64::MAX as u128 + 1,
            (1u128 << 64) + 1,
            (1u128 << 96) - 1,
            1u128 << 96,
            (1u128 << 127) - 1,
            1u128 << 127,
            (1u128 << 127) + 1,
            u128::MAX - 2,
            u128::MAX - 1,
            u128::MAX,
        ];

        for &d in divisors {
            let his = if d == 0 {
                [0, 1, u128::MAX, 0, 0]
            } else {
                [0, 1.min(d - 1), d / 2, d - 1, d]
            };
            let los = [
                0,
                1,
                u64::MAX as u128,
                1u128 << 64,
                u128::MAX - 1,
                u128::MAX,
            ];
            for hi in his {
                for lo in los {
                    assert_eq!(
                        div_rem_256_by_128(hi, lo, d),
                        ref_div_rem_256_by_128(hi, lo, d),
                        "mismatch for hi={hi:#x}, lo={lo:#x}, d={d:#x}"
                    );
                }
            }
        }

        // Critical div_3by2 edge cases where normalized top limbs satisfy u2 == d1 and u1 == d0 - 1.
        for shift in 0..64u32 {
            let d = (((1u128 << 127) | 1) >> shift).max((u64::MAX as u128) + 1);
            let hi = d - 1;
            for lo in [0, 1, u128::MAX - 1, u128::MAX] {
                assert_eq!(
                    div_rem_256_by_128(hi, lo, d),
                    ref_div_rem_256_by_128(hi, lo, d),
                    "shift={shift}, hi={hi:#x}, lo={lo:#x}, d={d:#x}"
                );
            }
        }

        // Deterministic PRNG across all bit widths (1..=128).
        let mut rng = SplitMix64(0x1234_5678_9abc_def0);
        for i in 0..10_000 {
            let dbits = (i % 128) as u32 + 1;
            let dmask = if dbits == 128 {
                u128::MAX
            } else {
                (1u128 << dbits) - 1
            };
            let d = (rng.next_u128() & dmask) | (1u128 << (dbits - 1));
            let hi = rng.next_u128() % d;
            let lo = rng.next_u128();
            assert_eq!(
                div_rem_256_by_128(hi, lo, d),
                ref_div_rem_256_by_128(hi, lo, d),
                "rng iter {i}: hi={hi:#x}, lo={lo:#x}, d={d:#x}"
            );
        }
    }

    #[test]
    fn test_div_rem_u128_and_rounding_div_all_modes() {
        let vals_u: &[u128] = &[
            0,
            1,
            2,
            3,
            5,
            10,
            u64::MAX as u128 - 1,
            u64::MAX as u128,
            u64::MAX as u128 + 1,
            (1u128 << 96) + 7,
            (1u128 << 127) - 1,
            1u128 << 127,
            (1u128 << 127) + 1,
            u128::MAX - 1,
            u128::MAX,
        ];
        for &a in vals_u {
            for &b in vals_u {
                if b != 0 {
                    assert_eq!(div_rem_u128(a, b), (a / b, a % b), "a={a:#x}, b={b:#x}");
                }
                for r in ALL_ROUNDINGS {
                    assert_eq!(
                        a.rounding_div(b, r),
                        a.do_rounding_div(b, r),
                        "u128 rounding_div a={a:#x}, b={b:#x}, r={r:?}"
                    );
                }
            }
        }

        let vals_i: &[i128] = &[
            i128::MIN,
            i128::MIN + 1,
            i128::MIN / 2,
            -(u64::MAX as i128) - 1,
            -(u64::MAX as i128),
            i64::MIN as i128,
            -5,
            -3,
            -2,
            -1,
            0,
            1,
            2,
            3,
            5,
            i64::MAX as i128,
            u64::MAX as i128,
            (u64::MAX as i128) + 1,
            i128::MAX / 2,
            i128::MAX - 1,
            i128::MAX,
        ];
        for &a in vals_i {
            for &b in vals_i {
                for r in ALL_ROUNDINGS {
                    assert_eq!(
                        a.rounding_div(b, r),
                        a.do_rounding_div(b, r),
                        "i128 rounding_div a={a:#x}, b={b:#x}, r={r:?}"
                    );
                }
            }
        }

        let mut rng = SplitMix64(0xfedc_ba98_7654_3210);
        for i in 0..5_000 {
            let dbits = (i % 128) as u32 + 1;
            let dmask = if dbits == 128 {
                u128::MAX
            } else {
                (1u128 << dbits) - 1
            };
            let b = (rng.next_u128() & dmask) | (1u128 << (dbits - 1));
            let a = rng.next_u128();
            assert_eq!(div_rem_u128(a, b), (a / b, a % b));
        }
    }

    #[test]
    fn test_calc_mul_div_all_rounding_modes_and_overflow() {
        // Explicit u128 boundary & rounding-overflow cases (including reduce2_big c >= 2^127).
        let u_cases: &[(u128, u128, u128)] = &[
            (u128::MAX, u128::MAX, 0),
            (u128::MAX, u128::MAX, u128::MAX),
            (u128::MAX, u128::MAX - 1, u128::MAX),
            (u128::MAX, u128::MAX, u128::MAX - 1),
            (u128::MAX, 1u128 << 127, 1u128 << 127),
            (u128::MAX, (1u128 << 127) + 1, 1u128 << 127),
            (u128::MAX, (1u128 << 127) - 1, 1u128 << 127),
            (u128::MAX, u64::MAX as u128, u64::MAX as u128),
            (u128::MAX, u64::MAX as u128 + 1, u64::MAX as u128 + 2),
            (u128::MAX, u128::MAX - 1, u128::MAX - 1),
            ((1u128 << 127) + 3, (1u128 << 127) + 5, (1u128 << 127) + 7),
            // Exact half-tie with 256-bit product: (2^127 + 1) * 2^126 / 2^127 => r = 2^126 = c / 2
            ((1u128 << 127) + 1, 1u128 << 126, 1u128 << 127),
            ((1u128 << 127) + 2, (1u128 << 127) + 1, (1u128 << 127) + 2),
            ((1u128 << 127) + 3, (1u128 << 127) + 1, (1u128 << 127) + 2),
        ];
        for &(a, b, c) in u_cases {
            for r in ALL_ROUNDINGS {
                assert_eq!(
                    a.calc_mul_div(b, c, r),
                    ref_u128_calc_mul_div(a, b, c, r),
                    "u128 calc_mul_div({a:#x}, {b:#x}, {c:#x}, {r:?})"
                );
            }
        }

        // Explicit i128 boundary & sign/overflow cases.
        let i_cases: &[(i128, i128, i128)] = &[
            (i128::MIN, -1, 0),
            (i128::MIN, -1, 1),
            (i128::MIN, -1, -1),
            (i128::MIN, i128::MIN, i128::MIN),
            (i128::MIN, i128::MIN, i128::MAX),
            (i128::MIN, i128::MAX, i128::MIN),
            (i128::MIN, i128::MAX, i128::MAX),
            (i128::MAX, i128::MAX, i128::MAX),
            (i128::MAX, i128::MAX, i128::MIN),
            (i128::MAX, -i128::MAX, i128::MAX),
            // Rounding from -i128::MAX to i128::MIN (valid) vs +i128::MAX to +2^127 (overflow)
            (i128::MIN + 1, 3, 3),
            (i128::MAX, 3, 3),
            (i128::MIN, 3, 4),
            (i128::MIN, -3, 4),
            (i128::MAX, 2, 2),
            (i128::MAX, 4, 4),
            // Just under i128::MAX with non-zero remainder near half-tie
            (i128::MAX, i128::MAX - 1, i128::MAX),
            (-i128::MAX, i128::MAX - 1, i128::MAX),
            (i128::MIN + 1, i128::MAX, i128::MAX - 1),
            (i128::MIN, i128::MAX - 1, i128::MAX),
            // Exact half-tie with 256-bit product for signed i128 (positive and negative)
            ((1i128 << 126) + 1, 1i128 << 125, 1i128 << 126),
            (-((1i128 << 126) + 1), 1i128 << 125, 1i128 << 126),
            ((1i128 << 126) + 1, 1i128 << 125, -(1i128 << 126)),
            (i128::MIN, i128::MIN + 1, i128::MIN),
        ];
        for &(a, b, c) in i_cases {
            for r in ALL_ROUNDINGS {
                assert_eq!(
                    a.calc_mul_div(b, c, r),
                    ref_i128_calc_mul_div(a, b, c, r),
                    "i128 calc_mul_div({a}, {b}, {c}, {r:?})"
                );
            }
        }

        // Deterministic PRNG cross-check across all 5 rounding modes for u128 & i128.
        let mut rng = SplitMix64(0xdead_beef_cafe_babe);
        for _ in 0..2_000 {
            let a = rng.next_u128();
            let b = rng.next_u128();
            let c = rng.next_u128() | 1;
            for r in ALL_ROUNDINGS {
                assert_eq!(a.calc_mul_div(b, c, r), ref_u128_calc_mul_div(a, b, c, r));
                let ia = a as i128;
                let ib = b as i128;
                let ic = c as i128;
                assert_eq!(
                    ia.calc_mul_div(ib, ic, r),
                    ref_i128_calc_mul_div(ia, ib, ic, r)
                );
            }
        }
    }
}
