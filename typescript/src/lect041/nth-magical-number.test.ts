import { assertEquals } from '@std/assert';
import { nthMagicalNumber } from './nth-magical-number.ts';

Deno.test({
  name: 'Test nthMagicalNumber 1',
  timeout: 1000,
  fn: () => {
    const n = 1;
    const a = 2;
    const b = 3;
    assertEquals(nthMagicalNumber(n, a, b), 2);
  }
});

Deno.test({
  name: 'Test nthMagicalNumber 2',
  timeout: 1000,
  fn: () => {
    const n = 4;
    const a = 2;
    const b = 3;
    assertEquals(nthMagicalNumber(n, a, b), 6);
  }
});
