/*
  semgrep-requirements

  Uses the upstream requirements grammar without adding pattern syntax.
*/

// QuickJS must load the upstream ES module via import, not require.
import base_grammar from '../tree-sitter-requirements/grammar.js';

export default grammar(base_grammar, {
  name: 'requirements',

  conflicts: ($, previous) => previous.concat([
  ]),

  /*
     Support for semgrep ellipsis ('...') and metavariables ('$FOO'),
     if they're not already part of the base grammar.
  */
  rules: {
  /*
    semgrep_ellipsis: $ => '...',

    _expression: ($, previous) => choice(
      $.semgrep_ellipsis,
      ...previous.members
    ),
  */
  }
});
