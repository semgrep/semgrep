# The type alias forces both the pattern and target through tree-sitter.

# ERROR:
try:
    work()
except* errors.ParseError, ValueError, RuntimeError:
    type Alias = ParseError
    recover()
else:
    finish()
finally:
    cleanup()

try:
    work()
except* errors.ParseError, TypeError, RuntimeError:
    type Alias = ParseError
    recover()
else:
    finish()
finally:
    cleanup()
