enum SwitchCond {
    static func choose(_ n: Int) -> Int {
        switch n {
        #if DEBUG
        case 1: return 10
        #else
        case 1: return 11
        #endif
        case 2:
            #if DEBUG
            log("two")
            #elseif STAGING
            log("staging")
            #else
            log("prod")
            #endif
            return 20
        default:
            return 0
        }
    }
}

#if hasFeature(StrictConcurrency) && hasAttribute(Sendable) && _runtime(_ObjC) && _endian(little) && _ptrauth(_arm64e)
#if canImport(Foundation.NSDate, _version: 1.2.3)
#elseif canImport(OtherMod, _underlyingVersion: "2.0")
#endif
@available(macOS 14, *)
func condFunc() {}
#endif

class WithDiag {
    #warning("class diagnostic")
    var x: Int = 1
}

enum EnumWithDiag {
    #sourceLocation(file: "virtual.swift", line: 42)
    case a
}

protocol ProtoWithDiag {
    #warning("protocol diagnostic")
    func req()
}

#if FLAG
@MainActor
#endif
func annotatedCond() {}

func postfixIfChain() {
    let view = Text("Hello")
        #if os(iOS)
        .padding()
        #elseif os(macOS)
        .frame(width: 100)
        #else
        .hidden()
        #endif
        .opacity(0.5)
    render(
        Text("Nested")
        #if os(iOS)
            .padding()
        #endif
    )
    let rawInterp = #"line is \#(#line)"#
    _ = (view, rawInterp)
}

struct CondAccessorsAndObservers {
    var computed: Int {
        #if DEBUG
        mutating get { 1 }
        set { }
        #else
        get { 2 }
        #endif
    }

    var observed: Int = 0 {
        #if DEBUG
        willSet { print(newValue) }
        didSet { print(observed) }
        #endif
    }
}
