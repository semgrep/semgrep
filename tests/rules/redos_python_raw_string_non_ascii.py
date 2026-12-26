import re

# ok: redos-python-raw-string-non-ascii
two_bytes = re.compile(r"[aé]")

# ok: redos-python-raw-string-non-ascii
three_bytes = re.compile(r"[a’]")

# ok: redos-python-raw-string-non-ascii
four_bytes = re.compile(r"[a😀]")

# ok: redos-python-raw-string-non-ascii
ascii_class = re.compile(r"[a-z\d]+")

# ruleid: redos-python-raw-string-non-ascii
vulnerable_non_ascii_class = re.compile(r"([a’]+)+$")

# ruleid: redos-python-raw-string-non-ascii
vulnerable_ascii_class = re.compile(r"([a-z]+)+$")
