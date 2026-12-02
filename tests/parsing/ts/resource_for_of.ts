async function resources(items) {
  for (using item = acquire(); check(item); step(item)) { consume(item); }
  for (await using item = acquireAsync(); check(item); step(item)) { consume(item); }
  for (using item of items) { consume(item); }
  for (await using item of items) { consume(item); }
  for await (using item of items) { consume(item); }
  for (const of of items) { consume(of); }
  for (let of in items) { consume(of); }
  for (var of of items) { consume(of); }
}
