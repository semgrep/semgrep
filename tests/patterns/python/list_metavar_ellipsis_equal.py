# Both sides bind the same elements.
# ERROR:
a = [1, 2, 3, 1, 2]
# ERROR:
b = [3]
# ERROR:
c = ["x", 3, "x"]
# Different elements on each side: no match.
d = [1, 2, 3, 2, 1]
# Different lengths on each side: no match.
e = [1, 3, 1, 1]
