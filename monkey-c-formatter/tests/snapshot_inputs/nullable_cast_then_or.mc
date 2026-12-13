import Toybox.Lang;

class C {
    function f(a, b) {
        var bits = a as Number? | b;
        var either = a as Boolean? or b;
        return [bits, either];
    }
}
