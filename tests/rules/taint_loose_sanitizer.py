def ok_inline():
  # ok: missing
  qux(foo.bar(user_input))

def ok_assign():
  clean = foo.bar(user_input)
  # ok: missing
  qux(clean)

def ok_assign_nested():
  clean = foo.bar(baz(user_input))
  # ok: missing
  qux(clean)

def bad_assign():
  dirty = user_input
  # ruleid: missing
  qux(dirty)

def ok_nested_sink_in_assigned_sanitizer():
  # With default `exact: false`, the nested sink inside `foo.bar(...)` is also
  # sanitized (unlike `exact: true`).
  # ok: missing
  clean = foo.bar(qux(user_input))
  # ok: missing
  qux(clean)

def ok_assign_tainted_var_no_side_effect():
  x = user_input
  clean = foo.bar(x)
  # ok: missing
  qux(clean)
  # Sanitizing into `clean` must not clean `x` itself.
  # ruleid: missing
  qux(x)

def ok_reassign_tainted_var():
  x = user_input
  x = foo.bar(x)
  # ok: missing
  qux(x)
