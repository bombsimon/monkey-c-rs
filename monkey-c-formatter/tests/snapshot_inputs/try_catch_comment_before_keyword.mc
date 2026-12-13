function f() {
    try {
        g();
    }
    // c
    catch (e instanceof E) {
        h();
    }
    // d
    catch (e) {
        h();
    } // e
    finally {
        i();
    }

    try { g(); } /* inline */ catch (e) { h(); }
}
