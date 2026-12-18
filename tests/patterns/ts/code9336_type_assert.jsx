function Text(value) {
  //ERROR: match
  return (<string, number>code9336_operand(value));
}

function Nested(value) {
  return (<Foo<string, number>>value);
}
