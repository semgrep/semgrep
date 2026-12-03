def yay_works():
  decoded = baz(user_input)
  # ruleid: missing
  qux(decoded)

def uh_oh():
  decoded = baz(user_input)
  # Because the sanitizer is "exact", the `decoded` is not considered sanitized
  # as it would have normally been.
  # ruleid: missing
  return foo.bar(qux(decoded))

def ok_inline():
  # The sanitizer call itself is sanitized when passed to the sink inline.
  # ok: missing
  qux(foo.bar(user_input))

def ok_assign():
  # The sanitizer call itself is still sanitized when its result is first
  # assigned to a variable, exactly as when passed to the sink inline.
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

def bad_nested_sink_in_assigned_sanitizer():
  # The sink nested inside the sanitizer call is still reported: only the
  # call evaluation itself is sanitized, not the whole instruction.
  # ruleid: missing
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
