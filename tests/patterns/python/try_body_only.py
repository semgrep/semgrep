# ERROR:
try:
    process(item, style)
except ValueError:
    handle()

# ERROR:
try:
    process(other)
except* TypeError:
    handle()

try:
    skip(item)
except ValueError:
    handle()

# As with other try patterns, an unmatched finally branch prevents a match.
try:
    process(item)
finally:
    reset()

process(outside_try)
