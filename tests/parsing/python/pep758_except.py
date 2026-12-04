# PEP 758 (Python 3.14): unparenthesized exception type lists.
# The type alias forces tree-sitter instead of the Menhir parser.
type ErrorAlias = OSError

try:
    pass
except ValueError, TypeError:
    pass
except KeyError, IndexError, ErrorAlias:
    pass
except:
    recover()

try:
    pass
except * ValueError, TypeError, RuntimeError:
    pass
except* OSError as e:
    recover(e)
else:
    finish()
finally:
    cleanup()

try:
    work()
finally:
    cleanup()
