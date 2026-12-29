<?php

// Reserved words are valid named argument labels since PHP 8.0.
$event = new Changed(
    previous: 'a',
    new: 'b',
);

foo(clone: 1);
foo(include: 1);
foo(include_once: 1);
foo(list: 1);
foo(print: 1);
foo(require: 1);
foo(require_once: 1);
foo(yield: 1);

// These words must still parse as expressions in argument position.
foo(new Bar(), clone $x, print 'a', list: [1]);
foo($c ? new Bar() : clone $x);
