fn calls(var: &str) {
    // ERROR: match
    record("");
    // ERROR: match
    record(b"");
    // ERROR: match
    record(c"");
    // ERROR: match
    record("hello");
    // ERROR: match
    record(b"escaped\n");
    // ERROR: match
    record(c"\x41\"");
    // ERROR: match
    record("\\");
    // ERROR: match
    record("\"\"");

    record(var);
    record(123);
    record();
}
