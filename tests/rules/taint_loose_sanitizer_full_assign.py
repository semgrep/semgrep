def full_assign_source_still_checked():
  # `foo.bar(...)` is a default (`exact: false`) sanitizer, but the whole
  # assignment `clean = foo.bar(...)` matches a source. The instruction origin
  # must still be checked, so `clean` is tainted by the assignment itself.
  clean = foo.bar(safe_input)
  # ruleid: full-assign-source
  qux(clean)

def no_source_no_taint():
  clean = baz(safe_input)
  # ok: full-assign-source
  qux(clean)
