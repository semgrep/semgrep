fn eq_calls() {
    // ERROR: match
    pair("same", "same");
    // ERROR: match
    pair(b"same", b"same");
    // ERROR: match
    pair(c"same", c"same");
    // ERROR: match
    pair("", "");
    // ERROR: match
    pair(b"", b"");
    // ERROR: match
    pair(c"", c"");
    // ERROR: match
    pair("\\", "\\");
    // ERROR: match
    pair(b"\\", b"\\");
    // ERROR: match
    pair(c"\x41\"", c"\x41\"");

    pair("same", "other");
    pair(b"a", b"b");
    pair(c"a", c"b");
}
