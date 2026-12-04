# ERROR: match
a = t"prefix {foo} suffix"

# ERROR: match
b = T"{bar}"

c = f"prefix {foo} suffix"
d = "prefix {foo} suffix"
e = t"no interpolation"
