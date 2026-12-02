async function testResourceTaint() {
  using res = source(1);
  // ruleid: resource-taint
  sink(res);

  await using asyncRes = source(2);
  // ruleid: resource-taint
  sink(asyncRes);

  for (using item of source(3)) {
    // ruleid: resource-taint
    sink(item);
  }

  for (await using asyncItem of source(4)) {
    // ruleid: resource-taint
    sink(asyncItem);
  }

  for (using classicItem = source(5); check(classicItem); step(classicItem)) {
    // ruleid: resource-taint
    sink(classicItem);
  }

  using safe = clean();
  // ok: resource-taint
  sink(safe);

  for (using safeItem of cleanItems()) {
    // ok: resource-taint
    sink(safeItem);
  }
}
