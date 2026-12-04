# PEP 750 template strings — t-strings (Python 3.14).

# Basic t-string with an interpolation.
greeting = t"Hello {name}"

# Nested format spec, conversion, and the debug marker.
padded = T"{value!r:>{width}}"
debug = t"{value=}"

# Multiple interpolations and tuple values.
combined = t"{name} has {value, unit} items"

# Adjacent raw and empty templates are not ordinary strings.
rt'\n{value}' Tr""
