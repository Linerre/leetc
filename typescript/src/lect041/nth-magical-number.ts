import { gcd, lcm } from './lcd-gcm.ts';

export function nthMagicalNumber(n: number, a: number, b: number): number {
  const least = lcm(a,b);
  let ans = 0;
  for (let l = 0, r = Math.min(a, b) * n, m = 0; l <= r;) {
    m = Math.floor((l + r) / 2);
    const threshold = Math.floor(m/a) + Math.floor(m/b) - Math.floor(m/least);
    if (threshold >= n) {
      ans = m;
      r = m - 1;
    } else {
      l = m + 1;
    }
  }
  return (ans % 1000000007);
};
