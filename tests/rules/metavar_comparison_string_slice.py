# ruleid: string-slice-suffix
compare_names(handler, handlerAsync)
# ok: string-slice-suffix
compare_names(other, handlerAsync)

# ruleid: string-slice-bounds
compare_slice("abcdef", "bcd", 1, 4)
# ruleid: string-slice-bounds
compare_slice("abcdef", "bcd", -5, -2)
# ruleid: string-slice-bounds
compare_slice("abcdef", "abcdef", -4294967296, 4294967296)
# ruleid: string-slice-bounds
compare_slice("abcdef", "", 5, 2)
# ruleid: string-slice-bounds
compare_slice("abcdef", "", 20, 30)
# ruleid: string-slice-bounds
compare_slice("", "", 0, 2)
# ruleid: string-slice-bounds
compare_slice("aé界z", "é界", 1, 3)
# ok: string-slice-bounds
compare_slice("abcdef", "abc", 1, 4)
# ok: string-slice-bounds
compare_slice("abcdef", "abcdef", "invalid", 6)

# ruleid: string-slice-omitted-start
compare_prefix("abcdef", "abc")
# ok: string-slice-omitted-start
compare_prefix("abcdef", "def")

# ruleid: string-slice-omitted-end
compare_suffix("abcdef", "def")
# ok: string-slice-omitted-end
compare_suffix("abcdef", "abc")

# ruleid: string-slice-full
compare_full("abcdef", "abcdef")
# ok: string-slice-full
compare_full("abcdef", "abc")

# ruleid: string-slice-step
compare_step("abcdef", "abcdef", 1)
# ok: string-slice-step
compare_step("abcdef", "ace", 2)
# ok: string-slice-step
compare_step("abcdef", "", 0)

# ruleid: string-slice-bounds
compare_slice("abcdef", "bc", 1, 3)
