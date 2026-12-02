// ERROR: match
for (const of of items) { consume(of); }
// ERROR: match
for (const item of items) { consume(item); }
for (let of in items) { consume(of); }
