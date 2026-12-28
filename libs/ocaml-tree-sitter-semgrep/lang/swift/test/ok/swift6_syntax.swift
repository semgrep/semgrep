struct Matrix<let rows: Int, Element: ~Copyable>: ~Copyable {
    var data: [3 of Int] = [1, 2, 3]
    var index: [Int].Index?
}

enum MyError: Error { case bad }

func transfer(_ x: sending Int, on actor: isolated any Actor) throws(MyError) -> sending Int {
    let y = copy x
    return consume y
}

@backDeployed(before: macOS 14)
nonisolated(unsafe) var globalCounter = 0

func useUnsafe(_ ptr: UnsafePointer<Int>) {
    let _ = unsafe ptr.pointee
    let `my var` = 0x1.8p2
    let _ = #isolation
    _ = `my var`
}
