typedef Callback as Method(first /* comment */, second as Number) as Void;

typedef Shape as interface {
    function foo(a /* comment */, /* comment */ b as Number) as Void;
};

typedef Options as { /* comment */ :a as Number };

typedef OptionsOwnLine as {
    // comment
    :a as Number,
};
