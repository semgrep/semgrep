// `as` and `satisfies` are contextual keywords and valid variable names
// (semgrep/semgrep#12075). A parse gap here used to swallow the
// following statement, so `eval(...)` was silently missed.
let as = -1;
f(x ?? '');
//ERROR:
eval(x);

let satisfies = 1;
satisfies = 2;
//ERROR:
eval(x);

let as2 = -1;
as2 = 1;
//ERROR:
eval(x);
