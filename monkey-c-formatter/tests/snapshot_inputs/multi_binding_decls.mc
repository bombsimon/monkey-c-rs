var a, b, c;

const d, e, f = 1;

var g, h, i = 1 as Number;

var thisIsReallyLongSoEventuallyThisWouldWrap, thisOneIsAlsoVeryLongSoAtTheEndWeWouldWrap, andEvenTheThirdOneIsLong = 1 as Number;

var j = 1, k = 2;

var l = 1 as Number, m = 2 as Number;

class Foo {
    var x, y;
    const A = 1, B = 2;

    function f() {
        var i, j, k = 0;
        for (i = 0; i < 10; i += 1) {
            doX();
        }
    }

    private var firstLongBindingName = "some value", secondLongBindingName = "another value", thirdLongBindingName = 3;

    protected static var firstLongStaticName = "some value", secondLongStaticName = "another value", thirdLongStaticName = 3;
}

var firstLongBindingName = "some value", secondLongBindingName = "another value", thirdLongBindingName = 3;
