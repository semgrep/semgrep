struct Grid<let rows: Int, Element: ~Copyable,>: ~Copyable {
    var fixed: [3 of Int] = [1, 2, 3,]
    var sized: [rows of Int]
    var inlineRef: InlineArray<4, Int>
    var qualified: [Int].Index
    var qualifiedOpt: [String: Int].Index?
    var doubleOpt: Int??
}

enum Choice {
    case a(Int), b(Int)
}

func checkMacrosAndSyntax(_ c: Choice, _ anyVal: Any?) {
    let iso = #isolation
    #expect(iso != nil)
    _ = #Predicate<Int> { $0 > 0 }
    _ = #Predicate<Choice.Sub> { $0.id == 1 }
    _ = #Predicate<[Int]> { !$0.isEmpty }
    #if_custom(c)
    #elsewhere(c)
    #endif_extra()

    let `spaced ident` = 0x1.8p2
    let hexUnderscore = 0xF_Fp-4
    let opRes = 1
      <+- 2
    let _ = anyVal as? Int ?? 0
    let re = #/
      hello
      /#
    _ = (`spaced ident`, hexUnderscore, opRes, re)

    switch c {
    case .a(let x) where x > 0, .b(let x) where x < 0:
        print(x)
    default:
        break
    }
}

func constrainBracket<T>(_ x: T) where [Int].Index == Int {}
