// Drawing at random in a test that runs operations in random orders, with a
// seed, so that the test draws the same steps again for the seed that a
// failure names.

// A source of numbers from 0 up to 1 that the seed fixes, mulberry32.
export function seeded(seed: number): () => number {
  let state = seed;
  return () => {
    state = (state + 0x6d2b79f5) | 0;
    let t = Math.imul(state ^ (state >>> 15), 1 | state);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

// One of the items, which the source draws.
export function pick<T>(draw: () => number, items: readonly [T, ...T[]]): T {
  return items[Math.floor(draw() * items.length)] ?? items[0];
}
