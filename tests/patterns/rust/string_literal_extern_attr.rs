// ERROR: match
#[doc = "string literals"]
extern "C" fn matched_fn() {}

#[doc = "string literals"]
extern "Rust" fn wrong_abi() {}

#[doc = "other docs"]
extern "C" fn wrong_doc() {}
