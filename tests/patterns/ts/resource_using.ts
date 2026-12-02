async function resources() {
  // ERROR: match
  using first: Resource = acquire(1);
  // ERROR: match
  using second = acquire(2), third = other();
  const ordinary = acquire(3);
  let mutable = acquire(4);
  assigned = acquire(5);
  using unrelated = other();
  await using asynchronous = acquire(6);
}
