func buildView() {
    let view =
        // ERROR: match
        Text("Hello")
        #if os(iOS)
        .padding()
        #endif
        .opacity(0.5)
    _ = view
}
