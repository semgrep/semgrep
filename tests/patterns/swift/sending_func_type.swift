// ERROR: match
func acceptSending(_ cb: (sending Int) -> Int) {}

// OK: parameter in function type is not sending
func acceptPlain(_ cb: (Int) -> Int) {}
