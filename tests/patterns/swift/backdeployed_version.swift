// ERROR: match
@backDeployed(before: macOS 14.2)
func exactMatch() {}

@backDeployed(before: macOS 26.0)
func differentMajor() {}

@backDeployed(before: macOS 14.3)
func differentMinor() {}
