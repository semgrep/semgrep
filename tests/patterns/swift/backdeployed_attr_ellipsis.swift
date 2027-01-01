// ERROR: match
@backDeployed(before: macOS 14)
func backported() {}

@MainActor()
func other() {}
