fn matcher(x: &[u8]) {
    // ERROR: match
    match x {
        b"foo" => 1,
        c"bar" => 2,
        _ => 0,
    };

    match x {
        b"baz" => 1,
        c"bar" => 2,
        _ => 0,
    };

    match x {
        b"foo" => 1,
        c"qux" => 2,
        _ => 0,
    };
}
