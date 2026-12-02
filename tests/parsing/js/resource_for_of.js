async function resources(items) {
  for (using item of items) { consume(item); }
  for (await using item of items) { consume(item); }
  for await (using item of items) { consume(item); }
  for (const of of items) { consume(of); }
  for (let of in items) { consume(of); }
  for (var of of items) { consume(of); }
}
