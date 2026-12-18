// ERROR: match
struct NonCopy: ~Copyable {}

// OK: regular conformance
struct Regular: Copyable {}
