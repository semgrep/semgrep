enum MyErr: Error {
    case failed
}

@backDeployed(before: macOS 14)
nonisolated(unsafe) var globalState = 0

actor Worker {
    nonisolated(nonsending) func run(_ item: sending Int, on target: isolated any Actor) throws(MyErr) -> sending Int {
        let copied = copy item
        return consume copied
    }

    isolated deinit {}
}

struct Resource: ~Copyable {
    consuming func finish() {
        discard self
    }
}

func useEffects(
    _ cb: (sending Int) async throws(MyErr) -> Int,
    items: [Int]
) async throws(MyErr) {
    let sendIt = { (x: Int) -> sending Int in x }
    let effectClosure = { @MainActor (x: Int) async throws(MyErr) in print(x) }
    do throws(MyErr) {
        for unsafe x in items {
            _ = try await unsafe cb(sendIt(x))
        }
        for x in unsafe items {
            try await effectClosure(x)
        }
    } catch {
        throw error
    }
}

struct TypedInit {
    init() throws(MyErr) {}
    @objc() func emptyObjc() {}
}

protocol ThrowingSource {
    var value: Int { get throws(MyErr) }
    var mutable: Int { get nonmutating set }
}

var computedThrowing: Int {
    get throws(MyErr) { 1 }
}
