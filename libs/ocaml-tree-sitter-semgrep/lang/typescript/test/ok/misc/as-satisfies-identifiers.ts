// `as` and `satisfies` are contextual keywords and valid variable names.
// They must parse as ordinary identifiers (semgrep/semgrep#12075).
let as = -1;
f(x ?? '');
eval(x);

let satisfies = 1;
satisfies = 2;
eval(x);

let as2 = -1;
as2 = 1;
eval(x);

using as = getResource();
let y = using as T;
