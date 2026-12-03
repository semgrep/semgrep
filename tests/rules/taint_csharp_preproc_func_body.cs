class C {
    void TwoBranches()
#if A
    { return; }
#else
    {
        // ruleid: taint
        sink(source());
    }
#endif

    void ThreeBranches()
#if A
    { return; }
#elif B
    { return; }
#else
    {
        var x = source();
        // ruleid: taint
        sink(x);
    }
#endif

    void Safe()
#if A
    { return; }
#else
    {
        // ok: taint
        sink("safe");
    }
#endif
}
