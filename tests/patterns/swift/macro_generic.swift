func test<each T>() {
    // ERROR: match
    let _ = #Predicate<Int> { $0 > 0 }
    // ERROR: match
    let _ = #Predicate<Foo.Bar> { $0.id == 1 }
    // ERROR: match
    let _ = #Predicate<[Int]> { !$0.isEmpty }
    // ERROR: match
    let _ = #Predicate<each T> { true }
}
