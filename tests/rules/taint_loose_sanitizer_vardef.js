function ok_assign_vardef() {
  const clean = foo.bar(user_input);
  // ok: missing
  qux(clean);
}

function bad_assign_vardef() {
  const dirty = user_input;
  // ruleid: missing
  qux(dirty);
}
