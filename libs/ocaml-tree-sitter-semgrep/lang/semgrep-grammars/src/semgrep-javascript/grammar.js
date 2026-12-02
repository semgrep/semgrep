/*
  THIS IS NOW EMPTY SINCE WE USE THE TYPESCRIPT GRAMMAR TO
  PARSE JAVASCRIPT IN SEMGREP.

  semgrep-javascript

  Extends the standard javascript grammar with semgrep pattern constructs.
*/

const javascript_grammar = require('tree-sitter-javascript/grammar');

module.exports = grammar(javascript_grammar, {
  name: 'javascript',
  conflicts: ($, previous) => previous.concat([
    [$.using_declaration, $.primary_expression],
    [$.using_declaration, $._for_header, $.primary_expression],
  ]),
  rules: {
    // Resource declarations must not reserve `using` in ordinary expressions.
    _reserved_identifier: ($, previous) => choice(previous, 'using'),

    // JSX names are IdentifierNames, so JavaScript reserved words are valid
    // in tags, attributes, namespaces, and dotted component names.
    _jsx_identifier: ($, previous) => reserved('properties', previous),
    nested_identifier: ($, previous) => reserved('properties', previous),

    // Imported and exported names are IdentifierNames too; only local bindings
    // are restricted to non-reserved identifiers.
    _module_export_name: ($, previous) => reserved('properties', previous),

    decorator_member_expression: ($, previous) => {
      previous.content.members[2] = reserved('properties', previous.content.members[2]);
      return previous;
    },

    for_statement: ($, previous) => {
      previous.members[2].members[0].content = choice(
        $.lexical_declaration,
        $.variable_declaration,
        $.using_declaration,
      );
      return previous;
    },

    // Allow a bare '>' among JSX element children. The upstream external
    // scanner ends a jsx_text token at '>', but a literal '>' between
    // tags is valid JSX.
    _jsx_child: ($, previous) => choice(previous, '>'),
  }
});

// copy-pasted from the original grammar
function commaSep1(rule) {
  return seq(rule, repeat(seq(',', rule)));
}

// copy-pasted from the original grammar
function commaSep(rule) {
  return optional(commaSep1(rule));
}
