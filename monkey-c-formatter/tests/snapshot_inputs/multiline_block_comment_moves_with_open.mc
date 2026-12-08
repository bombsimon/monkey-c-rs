function f() {
    if (foo) { /* Hello
                  world */
        var y = 1;
    }
    if (foo) {
            /* Hello world */
        var x = 1;
    }
    if (foo) {
            /* Hello
                   world */
        var x = 1;
    }
    if (foo) {
        /* Hello
world */
        var x = 1;
    }
    if (foo) {
            /* -> Here
              |
       _______|
      |
      |
     See */
        var x = 1;
    }
    if (foo) { // First
                   // Second
     // Third
           // Fourth
        var x = 1;
    }
}
