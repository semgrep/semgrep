class C {
    void M(object o) {
        if (source() is var x) {
            // ruleid: taint
            sink(x);
        }
        if (source() is (var y)) {
            // ruleid: taint
            sink(y);
        }
        if (safe() is var z) {
            // ok: taint
            sink(z);
        }
    }
}
