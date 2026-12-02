fn braced_macros() {
    // ERROR: match
    json!({ "a": "b", "c": "", "d": b"\\", "e": c"" });
    // ERROR: match
    json!({ "a": c"val", "c": "", "d": b"\\", "e": c"" });

    json!({ "a": 123, "c": "", "d": b"\\", "e": c"" });
    json!({ "a": "b", "c": "nonempty", "d": b"\\", "e": c"" });
    json!({ "a": "b", "c": "", "d": b"x", "e": c"" });
}
