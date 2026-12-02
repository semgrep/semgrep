async function resources() {
  using first: Resource = acquire(), second = acquireOther();
  await using asynchronous = acquireAsync();
  consume(first, second, asynchronous);
}
