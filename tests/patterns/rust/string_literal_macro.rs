fn macros() {
    // ERROR: match
    stringify!(b"$X...", c"", "next");
    // ERROR: match
    stringify!(b"anything", c"", "next");

    stringify!(b"$X...", c"nonempty", "next");
    stringify!(b"$X...", c"", "other");
}
