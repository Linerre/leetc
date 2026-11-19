import { assertEquals } from '@std/assert';
import { gcd, lcm } from './lcd-gcm.ts';

Deno.test({
  name: 'Test GCD 1',
  timeout: 1000,
  fn: () => {
    const a = 17;
    const b = 25;
    assertEquals(gcd(a, b), 1);
  }
});

Deno.test({
  name: 'Test GCD 2',
  timeout: 1000,
  fn: () => {
    const a = 51 ;
    const b = 17;
    assertEquals(gcd(a, b), 17);
  }
});

Deno.test({
  name: 'Test LCM 1',
  timeout: 1000,
  fn: () => {
    const a = 15;
    const b = 10;
    assertEquals(lcm(a, b), 30);
  }
});

Deno.test({
  name: 'Test LCM 2',
  timeout: 1000,
  fn: () => {
    const a = 13;
    const b = 20;
    assertEquals(lcm(a, b), 260);
  }
});
