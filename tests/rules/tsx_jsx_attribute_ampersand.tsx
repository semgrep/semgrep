function A() {
  // ruleid: tsx-jsx-attribute-ampersand
  return <a title="AT&T" />;
}

function B() {
  // ruleid: tsx-jsx-attribute-ampersand
  return <a href="/search?a=1&b=2" />;
}

function C() {
  // ruleid: tsx-jsx-attribute-ampersand
  return <a title='a &' />;
}

function D() {
  // ok: tsx-jsx-attribute-ampersand
  return <a title="AT&amp;T" />;
}

function E() {
  // ok: tsx-jsx-attribute-ampersand
  return <a title="ATT" />;
}
