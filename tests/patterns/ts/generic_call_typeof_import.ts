async function f() {
  const a = await load<typeof import("./m")>();
  // ERROR: match
  mock<typeof import('./P')>('./P', () => { return {}; },);
  // ERROR: match
  mock<typeof import('./P')>('./P', () => ({}));
  load<typeof import("./m").Foo>();
  const fn = load<typeof import("./m")>;
  const cmp = a < typeof import("./m") && b > c;
  return [a, fn, cmp];
}
