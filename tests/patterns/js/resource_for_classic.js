async function resources() {
  // ERROR: match
  for (using item = acquire(1); check(item); step(item)) { consume(item); }
  for (await using item = acquire(2); check(item); step(item)) { consume(item); }
  for (const item = acquire(3); check(item); step(item)) { consume(item); }
}
