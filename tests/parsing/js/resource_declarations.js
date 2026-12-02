async function resources() {
  using first = acquire(), second = other();
  await using asynchronous = acquireAsync();
  consume(first, second, asynchronous);
}
