async function test() {
  const a = await load<typeof import("./m")>();
  mock<typeof import('./P')>('./P', () => { return {}; },);
  mock<typeof import('./P')>('./P', () => ({}));
  load<typeof import("./m").Foo>();
  const fn = load<typeof import("./m")>;
  const cmp = a < typeof import("./m") && b > c;
  return [a, fn, cmp];
}
