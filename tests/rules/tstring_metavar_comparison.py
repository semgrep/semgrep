#ruleid: test
sink(f"hello")

#ok: test
sink(t"hello")

x = t"hello"
#ok: test
sink(x)
