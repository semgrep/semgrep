async function resources() {
  // ERROR: match
  await using first = acquire(1);
  using synchronous = acquire(2);
  const ordinary = acquire(3);
  await using unrelated = other();
}
