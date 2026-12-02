async function resources(items) {
  // ERROR: match
  for (await using item of items) { consume(item); }
  for (using item of items) { consume(item); }
  for (const item of items) { consume(item); }
}
