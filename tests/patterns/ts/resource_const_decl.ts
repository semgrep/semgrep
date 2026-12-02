async function resources() {
  // ERROR: match
  const ordinary = acquire(1);
  using first = acquire(2);
  await using second = acquire(3);
}
