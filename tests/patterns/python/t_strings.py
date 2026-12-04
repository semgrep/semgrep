# ERROR:
greeting = t"Hello {render(name, style)!r:>{width}}"

# ERROR:
alternate = T"Hello {render(user)!r:>{columns}}"

formatted = f"Hello {render(name, style)!r:>{width}}"
plain = "Hello {render(name, style)!r:>{width}}"
wrong_conversion = t"Hello {render(name, style)!s:>{width}}"
wrong_call = t"Hello {describe(name, style)!r:>{width}}"
