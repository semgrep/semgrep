// The digits 8 and 9 in an escape like \8 or \08 used to be read as octal
// digits, which made the redos analyzer throw 'Failure "int_of_string"'
// and skip the whole file, including the finding on the last line.

// ok: redos-octal-escape
const eight = /[\8]/;

// ok: redos-octal-escape
const nine = /[\9]/;

// ok: redos-octal-escape
const nul = /\08/;

// ruleid: redos-octal-escape
const vulnerable = /^(a+)+$/;
