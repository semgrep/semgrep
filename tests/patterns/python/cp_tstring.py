x = f"hello {1}"
# ERROR: match
sink(x)

y = t"hello {1}"
sink(y)

z = t"hello"
sink(z)
