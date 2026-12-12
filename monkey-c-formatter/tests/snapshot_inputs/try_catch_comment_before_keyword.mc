function f() {
    try {
        g();
    }
    // c
    catch (e) {
        h();
    }
    // d
    catch (e instanceof E) {
        h();
    } // e
    finally {
        i();
    }

    try { g(); } /* inline */ catch (e) { h(); }
}
