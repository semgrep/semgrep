/*
  semgrep-swift

  Extends the standard swift grammar with semgrep pattern constructs.
*/

const base_grammar = require('tree-sitter-swift/grammar');

function replaceRuleMember(ruleName, container, expectedContainerType, index, expectedMemberType, transform) {
  if (!container || container.type !== expectedContainerType || !Array.isArray(container.members)) {
    throw new Error(`${ruleName}: expected ${expectedContainerType} container, got ${container && container.type}`);
  }
  const current = container.members[index];
  if (!current || current.type !== expectedMemberType) {
    throw new Error(`${ruleName}: expected ${expectedMemberType} at member[${index}], got ${current && current.type}`);
  }
  const members = container.members.slice();
  members[index] = transform(current);
  return { ...container, members };
}

module.exports = grammar(base_grammar, {
  name: 'swift',

  externals: ($, previous) => previous.concat([
    $._postfix_directive_if,
  ]),

  conflicts: ($, previous) => previous.concat([
    [$._three_dot_operator, $.semgrep_expression_ellipsis],
    [$._three_dot_operator, $.semgrep_expression_ellipsis, $.semgrep_ellipsis],
    // Upstream 0.7.4 workarounds: directive/switch/macro_invocation ambiguities.
    [$.switch_statement, $._local_statement],
    [$._local_statement, $.computed_property],
    [$._local_statement, $.willset_didset_block],
    [$._local_statement, $.willset_didset_block, $.computed_property],
    [$.computed_getter, $.computed_modify, $.computed_setter],
    [$.statements],
    [$._unannotated_type, $.type_parameter],
    [$.type_modifiers, $.type_parameter_modifiers],
  ]),

  /*
     Support for semgrep ellipsis ('...') and metavariables ('$FOO'),
     plus targeted workarounds for upstream tree-sitter-swift 0.7.4 bugs.
  */
  rules: {
    // Semgrep: `each(x)` is a call, while `each x` introduces a pack (do not
    // boost `repeat`: that breaks `repeat { ... } while`).
    // Upstream 0.7.4 workaround: `consume` and `copy` are also ordinary names
    // before `.member` or `{ ... }`; ownership expressions still win before an
    // operand. Do not boost `unsafe` (`unsafe .member()` / `unsafe { ... }`).
    _contextual_simple_identifier: ($, previous) => choice(
      ...previous.members.map(rule =>
        ["consume", "copy"].includes(rule.value) ? prec.dynamic(5, rule)
        : rule.value === "each" ? prec(2, rule)
        : rule
      ),
    ),

    // Upstream 0.7.4 workaround (fixed post-0.7.4 in a1d4a7b): keep `(args)`
    // and its trailing closure `{ ... }` in one call (`unsafe(arg) { ... }`).
    call_suffix: ($, previous) => ({
      ...previous,
      content: replaceRuleMember(
        "call_suffix",
        previous.content,
        "CHOICE",
        2,
        "SEQ",
        member => prec.dynamic(1, member),
      ),
    }),

    // Upstream 0.7.4 workaround: prefer closure `(params) in` over `@Attr(args)`.
    lambda_function_type: ($, previous) => prec.dynamic(1, previous),

    // Swift has an unbounded range operator which is also three dots. When we
    // are parsing a pattern, we will convert that into an ellipsis after it's
    // parsed, but let's use low precedence here so that normally we only
    // produce this node where the unbounded range operator cannot exist.
    semgrep_expression_ellipsis: $ => prec.dynamic(-1337, "..."),

    // Use "..." here and in semgrep_expression_ellipsis above, rather than
    // `$._three_dot_operator`, so that the conflicts list is easier to
    // understand.
    semgrep_ellipsis: $ => "...",

    semgrep_ellipsis_metavar : $ => /\$\.\.\.[a-zA-Z_][a-zA-Z_0-9]*/,
    // Lower lexical precedence than `simple_identifier`'s `$` token so it only
    // activates in keyword-restricted positions like `discard $X`.
    semgrep_metavar: $ => token(prec(-1, /\$[A-Z_][A-Z_0-9]*/)),

    /*
    * Unfortunately, `...>` is a valid custom operator in Swift, and it can
    * occur as part of an expression. So, for the pattern `<... 5 ...>`, it gets
    * lexed as `<...`, followed by the expression `5`, followed by a
    * `custom_operator` token. This doesn't fit the deep ellipsis rule, so it
    * results in a parse error.
    *
    * A proper fix would be to extend the scanner so that `...>` is its own
    * token, and then handle it separately in the grammar. This would be
    * complicated, and would likely present significant maintainability
    * challenges because the way custom scanners are structured does not invite
    * extensibility. We would probably have to maintain a fork of the scanner.
    *
    * Instead, we just replaced `...>` with `$.custom_operator` in this rule.
    * Unfortunately, it will prevent people from writing patterns like `<... 5
    * .+. 1 ...>` because the custom operator in the middle will get mistaken
    * for the end of the deep ellipsis. However, this can easily be worked
    * around with parentheses, and it's probably going to come up rarely, if
    * ever.
    */
    semgrep_deep_ellipsis: $ => seq("<...", $._expression, $.custom_operator),

    _expression: ($, previous) => choice(
      previous,
      $.semgrep_expression_ellipsis,
      $.semgrep_ellipsis_metavar,
      $.semgrep_deep_ellipsis,
    ),

    _unannotated_type: ($, previous) => choice(
      previous,
      $.semgrep_ellipsis,
    ),

    array_type: ($, previous) => choice(
      previous,
      seq(
        "[",
        field("count", $.semgrep_ellipsis),
        "of",
        field("element", $._type),
        "]",
      ),
    ),

    // Upstream 0.7.4 workaround: `macro_invocation` uses `type_parameters`,
    // rejecting `#Predicate<Foo.Bar>` and `#Predicate<[Int]>`. Prefer
    // `type_parameters` to preserve upstream trees and fall back to `type_arguments`.
    macro_invocation: ($, previous) => ({
      ...previous,
      content: {
        ...previous.content,
        content: replaceRuleMember(
          "macro_invocation",
          previous.content.content,
          "SEQ",
          2,
          "CHOICE",
          () => optional(choice(prec.dynamic(1, $.type_parameters), $.type_arguments)),
        ),
      },
    }),

    discard_statement: ($, previous) => choice(
      previous,
      prec.right(-2, seq(alias("discard", "discard"), $.semgrep_metavar)),
    ),

    _availability_argument: ($, previous) => choice(
      previous,
      $.semgrep_ellipsis,
    ),

    // Semgrep `...` + Upstream 0.7.4 workaround: allow `#warning`/`#error` in type bodies.
    _type_level_declaration: ($, previous) => choice (
      previous,
      $.semgrep_ellipsis,
      $.diagnostic,
    ),

    // Upstream 0.7.4 workaround (through `compilation_module_version` below,
    // paired with hunk 2 of `patches/scanner.patch`): 0.7.4 moved `directive`
    // and `diagnostic` out of `extras` into `_unary_expression`, breaking `#if`
    // around `switch` cases, computed accessors, property observers, `#if`
    // between `@attribute`s, `#warning` in protocol bodies, and SE-0308 postfix
    // `#if` member chains vs standalone `#if` statements.
    _protocol_member_declaration: ($, previous) => choice(previous, $.diagnostic),

    _unary_expression: ($, previous) => choice(
      ...previous.members.filter(rule => rule.name !== "directive" && rule.name !== "diagnostic"),
      $.postfix_ifconfig_expression,
    ),
    postfix_ifconfig_expression: ($) => prec.left(
      12,
      seq(
        field("target", choice($._navigable_type_expression, $._expression, $._parenthesized_type)),
        $._postfix_ifconfig_block,
      ),
    ),
    _postfix_ifconfig_block: ($) => seq(
      alias($._postfix_directive_if, "#if"),
      $._compilation_condition,
      repeat($.postfix_ifconfig_entry),
      repeat(seq(
        alias($._directive_elseif, "#elseif"),
        $._compilation_condition,
        repeat($.postfix_ifconfig_entry),
      )),
      optional(seq(
        alias($._directive_else, "#else"),
        repeat($.postfix_ifconfig_entry),
      )),
      alias($._directive_endif, "#endif"),
    ),
    postfix_ifconfig_entry: ($) => choice(
      prec.left(seq(
        $.navigation_suffix,
        repeat($.postfix_ifconfig_tail),
      )),
      alias($._postfix_ifconfig_block, $.postfix_ifconfig_nested),
    ),
    postfix_ifconfig_tail: ($) => choice(
      $.type_arguments,
      $.call_suffix,
      $._postfix_unary_operator,
      alias($._immediate_quest, "?"),
    ),

    _top_level_statement: ($, previous) => choice(previous, $.directive, $.diagnostic),
    _local_statement: ($, previous) => choice(previous, $.directive, $.diagnostic),

    computed_property: ($) => seq(
      "{",
      choice(
        optional($.statements),
        prec.dynamic(1, seq(
          repeat(seq(choice($.directive, $.diagnostic), optional($._semi))),
          seq(choice($.computed_getter, $.computed_setter, $.computed_modify), optional($._semi)),
          repeat(seq(choice($.computed_getter, $.computed_setter, $.computed_modify, $.directive, $.diagnostic), optional($._semi))),
        )),
      ),
      "}",
    ),

    willset_didset_block: ($) => prec.dynamic(1, seq(
      "{",
      repeat(seq(choice($.directive, $.diagnostic), optional($._semi))),
      seq(choice($.willset_clause, $.didset_clause), optional($._semi)),
      repeat(seq(choice($.willset_clause, $.didset_clause, $.directive, $.diagnostic), optional($._semi))),
      "}",
    )),

    switch_statement: ($, previous) => ({
      ...previous,
      content: replaceRuleMember(
        "switch_statement",
        previous.content,
        "SEQ",
        3,
        "REPEAT",
        member => repeat(choice(member.content, seq(choice($.directive, $.diagnostic), optional($._semi)))),
      ),
    }),

    statements: ($) => seq(
      $._local_statement,
      repeat(choice(seq($._semi, $._local_statement), $.directive, $.diagnostic)),
      optional($._semi),
    ),

    _locally_permitted_modifiers: ($, previous) => repeat1(choice(
      previous.content,
      seq($.attribute, repeat1($.directive)),
    )),

    // Upstream 0.7.4 workaround: missing Swift `#if` condition predicates.
    _compilation_condition: ($, previous) => choice(
      previous,
      seq(
        choice("hasFeature", "hasAttribute", "_runtime", "_endian", "_ptrauth"),
        "(", $.simple_identifier, ")",
      ),
      seq(
        "canImport", "(", $.simple_identifier, repeat(seq(".", $.simple_identifier)), ",",
        choice("_version", "_underlyingVersion"), ":",
        choice($.compilation_module_version, $._string_literal), ")",
      ),
    ),
    compilation_module_version: $ => token(/[0-9]+(\.[0-9]+)*/),

    type_parameter: ($, previous) => choice(
      previous,
      $.semgrep_ellipsis,
    ),

    navigation_suffix: ($, previous) => choice(
      previous,
      seq(
        $._dot,
        field("suffix", $.semgrep_ellipsis),
      ),
    ),

    parameter: ($, previous) => choice (
      previous,
      $.semgrep_ellipsis,
      $.semgrep_ellipsis_metavar
    )
  }
});
