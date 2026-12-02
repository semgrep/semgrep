#[doc = "string literals"]
extern "C" fn string_literals() {
    ("", b"", c"", "\\", "\"\"", b"\\", c"\\", c"\x41\"", "tail");
    stringify!(b"$X...", c"", "next");
    json!({ "a": "b", "c": "", "d": b"\\", "e": c"" });
    match "input" {
        "\"quote\"" => (),
        _ => (),
    }
    match b"byte" {
        b"byte" => (),
        _ => (),
    }
    match c"cstr" {
        c"cstr" => (),
        _ => (),
    }
}
