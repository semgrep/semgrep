// MATCH:
xs.map(x => foo(x))

// MATCH:
xs.map: x =>
  foo(x)

// ok
xs.map: x =>
  bar(x)
