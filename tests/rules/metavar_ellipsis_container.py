# ruleid: rest-has-secret
a = [1, "x", "secret"]
# ok: rest-has-secret
b = [1, "x"]
# `"secret"` is not after the leading 1.
# ok: rest-has-secret
c = ["secret", 1]
# ruleid: rest-text
d = [1, 2, 3]
# ok: rest-text
e = [1, 2, 3, 4]
