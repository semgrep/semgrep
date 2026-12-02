fn calls() {
    // ERROR: match
    record("", b"escaped\n", c"quote\"", value);
    // ERROR: match
    record("", b"escaped\n", c"quote\"", other(), "extra", tail);

    record("", b"escaped\t", c"quote\"", value);
    record("", b"escaped\n", c"quotes\"", value);
    record("", c"quote\"", b"escaped\n", value);
    record("", b"escaped\n", c"quote\"");
}
