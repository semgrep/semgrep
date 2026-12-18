(**
   Boilerplate to be used as a template when mapping the swift CST
   to another type of tree.
*)

module R = Tree_sitter_run.Raw_tree

(* Disable warnings against unused variables *)
[@@@warning "-26-27"]

(* Disable warning against unused 'rec' *)
[@@@warning "-39"]

type env = unit

let token (env : env) (tok : Tree_sitter_run.Token.t) =
  R.Token tok

let blank (env : env) () =
  R.Tuple []

let map_else_ (env : env) (tok : CST.else_) =
  (* else *) token env tok

let map_pat_4adc6d7 (env : env) (tok : CST.pat_4adc6d7) =
  (* pattern sourceLocation([^\r\n]*\
  ) *) token env tok

let map_ownership_modifier (env : env) (x : CST.ownership_modifier) =
  (match x with
  | `Weak tok -> R.Case ("Weak",
      (* "weak" *) token env tok
    )
  | `Unow_7c8c304 tok -> R.Case ("Unow_7c8c304",
      (* "unowned" *) token env tok
    )
  | `Unow_e455cde tok -> R.Case ("Unow_e455cde",
      (* "unowned(safe)" *) token env tok
    )
  | `Unow_8fda70e tok -> R.Case ("Unow_8fda70e",
      (* "unowned(unsafe)" *) token env tok
    )
  )

let map_conjunction_operator_custom (env : env) (tok : CST.conjunction_operator_custom) =
  (* conjunction_operator_custom *) token env tok

let map_optionally_valueful_control_keyword (env : env) (x : CST.optionally_valueful_control_keyword) =
  (match x with
  | `Ret tok -> R.Case ("Ret",
      (* "return" *) token env tok
    )
  | `Cont tok -> R.Case ("Cont",
      (* "continue" *) token env tok
    )
  | `Brk tok -> R.Case ("Brk",
      (* "break" *) token env tok
    )
  | `Yield tok -> R.Case ("Yield",
      (* "yield" *) token env tok
    )
  )

let map_async_modifier (env : env) (tok : CST.async_modifier) =
  (* async_modifier *) token env tok

let map_pat_b9a3713 (env : env) (tok : CST.pat_b9a3713) =
  (* pattern `[^\r\n`]+` *) token env tok

let map_member_modifier (env : env) (x : CST.member_modifier) =
  (match x with
  | `Over tok -> R.Case ("Over",
      (* "override" *) token env tok
    )
  | `Conv tok -> R.Case ("Conv",
      (* "convenience" *) token env tok
    )
  | `Requ tok -> R.Case ("Requ",
      (* "required" *) token env tok
    )
  | `Noni_opt_LPAR_choice_unsafe_RPAR (v1, v2) -> R.Case ("Noni_opt_LPAR_choice_unsafe_RPAR",
      let v1 = (* "nonisolated" *) token env v1 in
      let v2 =
        (match v2 with
        | Some (v1, v2, v3) -> R.Option (Some (
            let v1 = (* "(" *) token env v1 in
            let v2 =
              (match v2 with
              | `Unsafe tok -> R.Case ("Unsafe",
                  (* "unsafe" *) token env tok
                )
              | `Nons tok -> R.Case ("Nons",
                  (* "nonsending" *) token env tok
                )
              )
            in
            let v3 = (* ")" *) token env v3 in
            R.Tuple [v1; v2; v3]
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2]
    )
  )

let map_raw_str_interpolation_start (env : env) (tok : CST.raw_str_interpolation_start) =
  (* pattern \\#*\( *) token env tok

let map_multiline_comment_explicit (env : env) (() : CST.multiline_comment_explicit) =
  R.Tuple []

let map_escaped_identifier (env : env) (tok : CST.escaped_identifier) =
  (* pattern "\\\\[0\\\\tnr\"'\\n]" *) token env tok

let map_consume_operator (env : env) (x : CST.consume_operator) =
  (match x with
  | `Cons tok -> R.Case ("Cons",
      (* "consume" *) token env tok
    )
  | `Copy tok -> R.Case ("Copy",
      (* "copy" *) token env tok
    )
  )

let map_postfix_directive_if (env : env) (tok : CST.postfix_directive_if) =
  (* postfix_directive_if *) token env tok

let map_semgrep_ellipsis_metavar (env : env) (tok : CST.semgrep_ellipsis_metavar) =
  (* pattern \$\.\.\.[a-zA-Z_][a-zA-Z_0-9]* *) token env tok

let map_oneline_regex_literal (env : env) (tok : CST.oneline_regex_literal) =
  (* oneline_regex_literal *) token env tok

let map_tok_prec_n4_slash (env : env) (tok : CST.tok_prec_n4_slash) =
  (* tok_prec_n4_slash *) token env tok

let map_pat_f630af3 (env : env) (tok : CST.pat_f630af3) =
  (* pattern [^\r\n]* *) token env tok

let map_property_modifier (env : env) (x : CST.property_modifier) =
  (match x with
  | `Static tok -> R.Case ("Static",
      (* "static" *) token env tok
    )
  | `Dyna tok -> R.Case ("Dyna",
      (* "dynamic" *) token env tok
    )
  | `Opt tok -> R.Case ("Opt",
      (* "optional" *) token env tok
    )
  | `Class tok -> R.Case ("Class",
      (* "class" *) token env tok
    )
  | `Dist tok -> R.Case ("Dist",
      (* "distributed" *) token env tok
    )
  )

let map_implicit_semi (env : env) (tok : CST.implicit_semi) =
  (* implicit_semi *) token env tok

let map_tok_pat_c201ddc (env : env) (tok : CST.tok_pat_c201ddc) =
  (* tok_pat_c201ddc *) token env tok

let map_arrow_operator_custom (env : env) (tok : CST.arrow_operator_custom) =
  (* arrow_operator_custom *) token env tok

let map_raw_str_part (env : env) (tok : CST.raw_str_part) =
  (* raw_str_part *) token env tok

let map_catch_keyword (env : env) (tok : CST.catch_keyword) =
  (* catch_keyword *) token env tok

let map_bitwise_binary_operator (env : env) (x : CST.bitwise_binary_operator) =
  (match x with
  | `AMP tok -> R.Case ("AMP",
      (* "&" *) token env tok
    )
  | `BAR tok -> R.Case ("BAR",
      (* "|" *) token env tok
    )
  | `HAT tok -> R.Case ("HAT",
      (* "^" *) token env tok
    )
  | `LTLT tok -> R.Case ("LTLT",
      (* "<<" *) token env tok
    )
  | `GTGT tok -> R.Case ("GTGT",
      (* ">>" *) token env tok
    )
  )

let map_pat_888b548 (env : env) (tok : CST.pat_888b548) =
  (* pattern \{[0-9a-fA-F]+\} *) token env tok

let map_raw_str_continuing_indicator (env : env) (tok : CST.raw_str_continuing_indicator) =
  (* raw_str_continuing_indicator *) token env tok

let map_explicit_semi (env : env) (tok : CST.explicit_semi) =
  (* explicit_semi *) token env tok

let map_imm_tok_qmark (env : env) (tok : CST.imm_tok_qmark) =
  (* "?" *) token env tok

let map_oct_literal (env : env) (tok : CST.oct_literal) =
  (* oct_literal *) token env tok

let map_real_literal (env : env) (tok : CST.real_literal) =
  (* real_literal *) token env tok

let map_async_keyword_custom (env : env) (tok : CST.async_keyword_custom) =
  (* async_keyword_custom *) token env tok

let map_eq_custom (env : env) (tok : CST.eq_custom) =
  (* eq_custom *) token env tok

let map_parameter_ownership_modifier (env : env) (x : CST.parameter_ownership_modifier) =
  (match x with
  | `Borr tok -> R.Case ("Borr",
      (* "borrowing" *) token env tok
    )
  | `Cons tok -> R.Case ("Cons",
      (* "consuming" *) token env tok
    )
  | `Send tok -> R.Case ("Send",
      (* "sending" *) token env tok
    )
  | `Isol tok -> R.Case ("Isol",
      (* "isolated" *) token env tok
    )
  )

let map_semgrep_metavar (env : env) (tok : CST.semgrep_metavar) =
  (* semgrep_metavar *) token env tok

let map_bang_custom (env : env) (tok : CST.bang_custom) =
  (* bang_custom *) token env tok

let map_where_keyword (env : env) (tok : CST.where_keyword) =
  (* where_keyword *) token env tok

let map_directive_if (env : env) (tok : CST.directive_if) =
  (* directive_if *) token env tok

let map_imm_tok_bang (env : env) (tok : CST.imm_tok_bang) =
  (* "!" *) token env tok

let map_pat_df3f30e (env : env) (tok : CST.pat_df3f30e) =
  (* pattern warning([^\r\n]*\
  ) *) token env tok

let map_raw_str_end_part (env : env) (tok : CST.raw_str_end_part) =
  (* raw_str_end_part *) token env tok

let map_pat_88eeeaa (env : env) (tok : CST.pat_88eeeaa) =
  (* pattern [_\p{XID_Start}\p{Emoji}&&[^0-9#*]](\p{EMod}|\x{FE0F}\x{20E3}?)?([_\p{XID_Continue}\p{Emoji}\x{200D}](\p{EMod}|\x{FE0F}\x{20E3}?)?)* *) token env tok

let map_fake_try_bang (env : env) (tok : CST.fake_try_bang) =
  (* fake_try_bang *) token env tok

let map_statement_label (env : env) (tok : CST.statement_label) =
  (* statement_label *) token env tok

let map_as_bang_custom (env : env) (tok : CST.as_bang_custom) =
  (* as_bang_custom *) token env tok

let map_pat_dc892ba (env : env) (tok : CST.pat_dc892ba) =
  (* pattern \/((\/[^#])|[^\n])+\/# *) token env tok

let map_comparison_operator (env : env) (x : CST.comparison_operator) =
  (match x with
  | `LT tok -> R.Case ("LT",
      (* "<" *) token env tok
    )
  | `GT tok -> R.Case ("GT",
      (* ">" *) token env tok
    )
  | `LTEQ tok -> R.Case ("LTEQ",
      (* "<=" *) token env tok
    )
  | `GTEQ tok -> R.Case ("GTEQ",
      (* ">=" *) token env tok
    )
  )

let map_throws_keyword (env : env) (tok : CST.throws_keyword) =
  (* throws_keyword *) token env tok

let map_directive_elseif (env : env) (tok : CST.directive_elseif) =
  (* directive_elseif *) token env tok

let map_function_modifier (env : env) (x : CST.function_modifier) =
  (match x with
  | `Infix tok -> R.Case ("Infix",
      (* "infix" *) token env tok
    )
  | `Post tok -> R.Case ("Post",
      (* "postfix" *) token env tok
    )
  | `Prefix tok -> R.Case ("Prefix",
      (* "prefix" *) token env tok
    )
  )

let map_tok_dollar_pat_88eeeaa (env : env) (tok : CST.tok_dollar_pat_88eeeaa) =
  (* tok_dollar_pat_88eeeaa *) token env tok

let map_pat_c332828 (env : env) (tok : CST.pat_c332828) =
  (* pattern \$[0-9]+ *) token env tok

let map_rethrows_keyword (env : env) (tok : CST.rethrows_keyword) =
  (* rethrows_keyword *) token env tok

let map_value_binding_pattern (env : env) (x : CST.value_binding_pattern) =
  (match x with
  | `Var tok -> R.Case ("Var",
      (* "var" *) token env tok
    )
  | `Let tok -> R.Case ("Let",
      (* "let" *) token env tok
    )
  )

let map_custom_operator_ (env : env) (tok : CST.custom_operator_) =
  (* custom_operator_ *) token env tok

let map_pat_bfe1c73 (env : env) (tok : CST.pat_bfe1c73) =
  (* pattern (\/[^#]|[^/])*?\n[ \t]*\/# *) token env tok

let map_line_str_text (env : env) (tok : CST.line_str_text) =
  (* pattern "[^\\\\\"]+" *) token env tok

let map_double_optional_custom (env : env) (tok : CST.double_optional_custom) =
  (* double_optional_custom *) token env tok

let map_import_kind (env : env) (x : CST.import_kind) =
  (match x with
  | `Typeas tok -> R.Case ("Typeas",
      (* "typealias" *) token env tok
    )
  | `Struct tok -> R.Case ("Struct",
      (* "struct" *) token env tok
    )
  | `Class tok -> R.Case ("Class",
      (* "class" *) token env tok
    )
  | `Enum tok -> R.Case ("Enum",
      (* "enum" *) token env tok
    )
  | `Prot tok -> R.Case ("Prot",
      (* "protocol" *) token env tok
    )
  | `Let tok -> R.Case ("Let",
      (* "let" *) token env tok
    )
  | `Var tok -> R.Case ("Var",
      (* "var" *) token env tok
    )
  | `Func tok -> R.Case ("Func",
      (* "func" *) token env tok
    )
  )

let map_boolean_literal (env : env) (x : CST.boolean_literal) =
  (match x with
  | `True tok -> R.Case ("True",
      (* "true" *) token env tok
    )
  | `False tok -> R.Case ("False",
      (* "false" *) token env tok
    )
  )

let map_compilation_module_version (env : env) (tok : CST.compilation_module_version) =
  (* compilation_module_version *) token env tok

let map_eq_eq_custom (env : env) (tok : CST.eq_eq_custom) =
  (* eq_eq_custom *) token env tok

let map_hex_literal (env : env) (tok : CST.hex_literal) =
  (* hex_literal *) token env tok

let map_integer_literal (env : env) (tok : CST.integer_literal) =
  (* integer_literal *) token env tok

let map_disjunction_operator_custom (env : env) (tok : CST.disjunction_operator_custom) =
  (* disjunction_operator_custom *) token env tok

let map_inheritance_modifier (env : env) (x : CST.inheritance_modifier) =
  (match x with
  | `Final tok -> R.Case ("Final",
      (* "final" *) token env tok
    )
  )

let map_pat_c3dd7cb (env : env) (tok : CST.pat_c3dd7cb) =
  (* pattern \/\n *) token env tok

let map_directive_else (env : env) (tok : CST.directive_else) =
  (* directive_else *) token env tok

let map_hash_symbol_custom (env : env) (tok : CST.hash_symbol_custom) =
  (* hash_symbol_custom *) token env tok

let map_plus_then_ws (env : env) (tok : CST.plus_then_ws) =
  (* plus_then_ws *) token env tok

let map_nil_coalescing_operator_custom (env : env) (tok : CST.nil_coalescing_operator_custom) =
  (* nil_coalescing_operator_custom *) token env tok

let map_mutation_modifier (env : env) (x : CST.mutation_modifier) =
  (match x with
  | `Muta tok -> R.Case ("Muta",
      (* "mutating" *) token env tok
    )
  | `Nonm tok -> R.Case ("Nonm",
      (* "nonmutating" *) token env tok
    )
  )

let map_pat_cb3fb28 (env : env) (tok : CST.pat_cb3fb28) =
  (* pattern error([^\r\n]*\
  ) *) token env tok

let map_as_quest_custom (env : env) (tok : CST.as_quest_custom) =
  (* as_quest_custom *) token env tok

let map_dot_custom (env : env) (tok : CST.dot_custom) =
  (* dot_custom *) token env tok

let map_directive_endif (env : env) (tok : CST.directive_endif) =
  (* directive_endif *) token env tok

let map_minus_then_ws (env : env) (tok : CST.minus_then_ws) =
  (* minus_then_ws *) token env tok

let map_as_custom (env : env) (tok : CST.as_custom) =
  (* as_custom *) token env tok

let map_multiline_comment (env : env) (tok : CST.multiline_comment) =
  (* multiline_comment *) token env tok

let map_default_keyword (env : env) (tok : CST.default_keyword) =
  (* default_keyword *) token env tok

let map_multi_line_str_text (env : env) (tok : CST.multi_line_str_text) =
  (* pattern "[^\\\\\"]+" *) token env tok

let map_bin_literal (env : env) (tok : CST.bin_literal) =
  (* bin_literal *) token env tok

let map_multiplicative_operator (env : env) (x : CST.multiplicative_operator) =
  (match x with
  | `STAR tok -> R.Case ("STAR",
      (* "*" *) token env tok
    )
  | `Tok_prec_n4_slash x -> R.Case ("Tok_prec_n4_slash",
      map_tok_prec_n4_slash env x
    )
  | `PERC tok -> R.Case ("PERC",
      (* "%" *) token env tok
    )
  )

let map_semi (env : env) (x : CST.semi) =
  (match x with
  | `Impl_semi tok -> R.Case ("Impl_semi",
      (* implicit_semi *) token env tok
    )
  | `Expl_semi tok -> R.Case ("Expl_semi",
      (* explicit_semi *) token env tok
    )
  )

let map_parameter_modifier (env : env) (x : CST.parameter_modifier) =
  (match x with
  | `Inout tok -> R.Case ("Inout",
      (* "inout" *) token env tok
    )
  | `ATes tok -> R.Case ("ATes",
      (* "@escaping" *) token env tok
    )
  | `ATau tok -> R.Case ("ATau",
      (* "@autoclosure" *) token env tok
    )
  | `Param_owne_modi x -> R.Case ("Param_owne_modi",
      map_parameter_ownership_modifier env x
    )
  )

let map_contextual_simple_identifier (env : env) (x : CST.contextual_simple_identifier) =
  (match x with
  | `Actor tok -> R.Case ("Actor",
      (* "actor" *) token env tok
    )
  | `Async tok -> R.Case ("Async",
      (* "async" *) token env tok
    )
  | `Cons tok -> R.Case ("Cons",
      (* "consume" *) token env tok
    )
  | `Copy tok -> R.Case ("Copy",
      (* "copy" *) token env tok
    )
  | `Disc tok -> R.Case ("Disc",
      (* "discard" *) token env tok
    )
  | `Each tok -> R.Case ("Each",
      (* "each" *) token env tok
    )
  | `Lazy tok -> R.Case ("Lazy",
      (* "lazy" *) token env tok
    )
  | `Repeat tok -> R.Case ("Repeat",
      (* "repeat" *) token env tok
    )
  | `Pack tok -> R.Case ("Pack",
      (* "package" *) token env tok
    )
  | `Unsafe tok -> R.Case ("Unsafe",
      (* "unsafe" *) token env tok
    )
  | `Param_owne_modi x -> R.Case ("Param_owne_modi",
      map_parameter_ownership_modifier env x
    )
  )

let map_bang (env : env) (x : CST.bang) =
  (match x with
  | `Bang_custom tok -> R.Case ("Bang_custom",
      (* bang_custom *) token env tok
    )
  | `BANG tok -> R.Case ("BANG",
      (* "!" *) token env tok
    )
  )

let map_try_operator_type (env : env) (x : CST.try_operator_type) =
  (match x with
  | `Imm_tok_bang x -> R.Case ("Imm_tok_bang",
      map_imm_tok_bang env x
    )
  | `Imm_tok_qmark x -> R.Case ("Imm_tok_qmark",
      map_imm_tok_qmark env x
    )
  )

let map_range_operator (env : env) (x : CST.range_operator) =
  (match x with
  | `Open_ended_range_op tok -> R.Case ("Open_ended_range_op",
      (* "..<" *) token env tok
    )
  | `Three_dot_op tok -> R.Case ("Three_dot_op",
      (* "..." *) token env tok
    )
  )

let map_throws (env : env) (x : CST.throws) =
  (match x with
  | `Throws_kw tok -> R.Case ("Throws_kw",
      (* throws_keyword *) token env tok
    )
  | `Rethrs_kw tok -> R.Case ("Rethrs_kw",
      (* rethrows_keyword *) token env tok
    )
  )

let map_possibly_async_binding_pattern_kind (env : env) ((v1, v2) : CST.possibly_async_binding_pattern_kind) =
  let v1 =
    (match v1 with
    | Some tok -> R.Option (Some (
        (* async_modifier *) token env tok
      ))
    | None -> R.Option None)
  in
  let v2 = map_value_binding_pattern env v2 in
  R.Tuple [v1; v2]

let map_custom_operator (env : env) (x : CST.custom_operator) =
  (match x with
  | `Tok_pat_c201ddc x -> R.Case ("Tok_pat_c201ddc",
      map_tok_pat_c201ddc env x
    )
  | `Custom_op_ tok -> R.Case ("Custom_op_",
      (* custom_operator_ *) token env tok
    )
  )

let map_locally_permitted_modifier (env : env) (x : CST.locally_permitted_modifier) =
  (match x with
  | `Owne_modi x -> R.Case ("Owne_modi",
      map_ownership_modifier env x
    )
  | `Inhe_modi x -> R.Case ("Inhe_modi",
      map_inheritance_modifier env x
    )
  | `Prop_beha_modi tok -> R.Case ("Prop_beha_modi",
      (* "lazy" *) token env tok
    )
  )

let map_discard_statement (env : env) (x : CST.discard_statement) =
  (match x with
  | `Disc_op_self_exp (v1, v2) -> R.Case ("Disc_op_self_exp",
      let v1 = (* "discard" *) token env v1 in
      let v2 = (* "self" *) token env v2 in
      R.Tuple [v1; v2]
    )
  | `Disc_semg_meta (v1, v2) -> R.Case ("Disc_semg_meta",
      let v1 = (* "discard" *) token env v1 in
      let v2 = (* semgrep_metavar *) token env v2 in
      R.Tuple [v1; v2]
    )
  )

let map_setter_specifier (env : env) ((v1, v2) : CST.setter_specifier) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_mutation_modifier env x
      ))
    | None -> R.Option None)
  in
  let v2 = (* "set" *) token env v2 in
  R.Tuple [v1; v2]

let map_modify_specifier (env : env) ((v1, v2) : CST.modify_specifier) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_mutation_modifier env x
      ))
    | None -> R.Option None)
  in
  let v2 = (* "_modify" *) token env v2 in
  R.Tuple [v1; v2]

let map_additive_operator (env : env) (x : CST.additive_operator) =
  (match x with
  | `Plus_then_ws tok -> R.Case ("Plus_then_ws",
      (* plus_then_ws *) token env tok
    )
  | `Minus_then_ws tok -> R.Case ("Minus_then_ws",
      (* minus_then_ws *) token env tok
    )
  | `PLUS tok -> R.Case ("PLUS",
      (* "+" *) token env tok
    )
  | `DASH tok -> R.Case ("DASH",
      (* "-" *) token env tok
    )
  )

let map_str_escaped_char (env : env) (x : CST.str_escaped_char) =
  (match x with
  | `Esca_id tok -> R.Case ("Esca_id",
      (* pattern "\\\\[0\\\\tnr\"'\\n]" *) token env tok
    )
  | `Uni_char_lit (v1, v2, v3) -> R.Case ("Uni_char_lit",
      let v1 = (* "\\" *) token env v1 in
      let v2 = (* "u" *) token env v2 in
      let v3 = map_pat_888b548 env v3 in
      R.Tuple [v1; v2; v3]
    )
  )

let map_class_member_separator (env : env) (x : CST.class_member_separator) =
  (match x with
  | `Semi x -> R.Case ("Semi",
      map_semi env x
    )
  | `Mult_comm_expl x -> R.Case ("Mult_comm_expl",
      map_multiline_comment_explicit env x
    )
  )

let map_assignment_and_operator (env : env) (x : CST.assignment_and_operator) =
  (match x with
  | `PLUSEQ tok -> R.Case ("PLUSEQ",
      (* "+=" *) token env tok
    )
  | `DASHEQ tok -> R.Case ("DASHEQ",
      (* "-=" *) token env tok
    )
  | `STAREQ tok -> R.Case ("STAREQ",
      (* "*=" *) token env tok
    )
  | `SLASHEQ tok -> R.Case ("SLASHEQ",
      (* "/=" *) token env tok
    )
  | `PERCEQ tok -> R.Case ("PERCEQ",
      (* "%=" *) token env tok
    )
  | `Equal_sign tok -> R.Case ("Equal_sign",
      (* eq_custom *) token env tok
    )
  )

let map_parameter_modifiers (env : env) (xs : CST.parameter_modifiers) =
  R.List (List.map (map_parameter_modifier env) xs)

let map_non_local_scope_modifier (env : env) (x : CST.non_local_scope_modifier) =
  (match x with
  | `Member_modi x -> R.Case ("Member_modi",
      map_member_modifier env x
    )
  | `Visi_modi (v1, v2) -> R.Case ("Visi_modi",
      let v1 =
        (match v1 with
        | `Public tok -> R.Case ("Public",
            (* "public" *) token env tok
          )
        | `Priv tok -> R.Case ("Priv",
            (* "private" *) token env tok
          )
        | `Inte tok -> R.Case ("Inte",
            (* "internal" *) token env tok
          )
        | `File tok -> R.Case ("File",
            (* "fileprivate" *) token env tok
          )
        | `Open tok -> R.Case ("Open",
            (* "open" *) token env tok
          )
        | `Pack tok -> R.Case ("Pack",
            (* "package" *) token env tok
          )
        )
      in
      let v2 =
        (match v2 with
        | Some (v1, v2, v3) -> R.Option (Some (
            let v1 = (* "(" *) token env v1 in
            let v2 = (* "set" *) token env v2 in
            let v3 = (* ")" *) token env v3 in
            R.Tuple [v1; v2; v3]
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2]
    )
  | `Func_modi x -> R.Case ("Func_modi",
      map_function_modifier env x
    )
  | `Muta_modi x -> R.Case ("Muta_modi",
      map_mutation_modifier env x
    )
  | `Prop_modi x -> R.Case ("Prop_modi",
      map_property_modifier env x
    )
  | `Param_modi x -> R.Case ("Param_modi",
      map_parameter_modifier env x
    )
  )

let map_simple_identifier (env : env) (x : CST.simple_identifier) =
  (match x with
  | `Pat_88eeeaa x -> R.Case ("Pat_88eeeaa",
      map_pat_88eeeaa env x
    )
  | `Pat_b9a3713 x -> R.Case ("Pat_b9a3713",
      map_pat_b9a3713 env x
    )
  | `Pat_c332828 x -> R.Case ("Pat_c332828",
      map_pat_c332828 env x
    )
  | `Tok_dollar_pat_88eeeaa x -> R.Case ("Tok_dollar_pat_88eeeaa",
      map_tok_dollar_pat_88eeeaa env x
    )
  | `Cont_simple_id x -> R.Case ("Cont_simple_id",
      map_contextual_simple_identifier env x
    )
  )

let map_postfix_unary_operator (env : env) (x : CST.postfix_unary_operator) =
  (match x with
  | `PLUSPLUS tok -> R.Case ("PLUSPLUS",
      (* "++" *) token env tok
    )
  | `DASHDASH tok -> R.Case ("DASHDASH",
      (* "--" *) token env tok
    )
  | `Bang x -> R.Case ("Bang",
      map_bang env x
    )
  )

let map_try_operator (env : env) ((v1, v2) : CST.try_operator) =
  let v1 = (* "try" *) token env v1 in
  let v2 =
    (match v2 with
    | `Opt_try_op_type opt -> R.Case ("Opt_try_op_type",
        (match opt with
        | Some x -> R.Option (Some (
            map_try_operator_type env x
          ))
        | None -> R.Option None)
      )
    | `Fake_try_bang tok -> R.Case ("Fake_try_bang",
        (* fake_try_bang *) token env tok
      )
    )
  in
  R.Tuple [v1; v2]

let map_equality_operator (env : env) (x : CST.equality_operator) =
  (match x with
  | `BANGEQ tok -> R.Case ("BANGEQ",
      (* "!=" *) token env tok
    )
  | `BANGEQEQ tok -> R.Case ("BANGEQEQ",
      (* "!==" *) token env tok
    )
  | `Eq_eq tok -> R.Case ("Eq_eq",
      (* eq_eq_custom *) token env tok
    )
  | `EQEQEQ tok -> R.Case ("EQEQEQ",
      (* "===" *) token env tok
    )
  )

let map_diagnostic (env : env) ((v1, v2) : CST.diagnostic) =
  let v1 = (* hash_symbol_custom *) token env v1 in
  let v2 =
    (match v2 with
    | `Pat_cb3fb28 v1 -> R.Case ("Pat_cb3fb28",
        map_pat_cb3fb28 env v1
      )
    | `Pat_df3f30e v1 -> R.Case ("Pat_df3f30e",
        map_pat_df3f30e env v1
      )
    | `Pat_4adc6d7 v1 -> R.Case ("Pat_4adc6d7",
        map_pat_4adc6d7 env v1
      )
    )
  in
  R.Tuple [v1; v2]

let map_shebang_line (env : env) ((v1, v2, v3) : CST.shebang_line) =
  let v1 = (* hash_symbol_custom *) token env v1 in
  let v2 = (* "!" *) token env v2 in
  let v3 = map_pat_f630af3 env v3 in
  R.Tuple [v1; v2; v3]

let map_prefix_unary_operator (env : env) (x : CST.prefix_unary_operator) =
  (match x with
  | `PLUSPLUS tok -> R.Case ("PLUSPLUS",
      (* "++" *) token env tok
    )
  | `DASHDASH tok -> R.Case ("DASHDASH",
      (* "--" *) token env tok
    )
  | `DASH tok -> R.Case ("DASH",
      (* "-" *) token env tok
    )
  | `PLUS tok -> R.Case ("PLUS",
      (* "+" *) token env tok
    )
  | `Bang x -> R.Case ("Bang",
      map_bang env x
    )
  | `AMP tok -> R.Case ("AMP",
      (* "&" *) token env tok
    )
  | `TILDE tok -> R.Case ("TILDE",
      (* "~" *) token env tok
    )
  | `Dot tok -> R.Case ("Dot",
      (* dot_custom *) token env tok
    )
  | `Custom_op x -> R.Case ("Custom_op",
      map_custom_operator env x
    )
  )

let map_as_operator (env : env) (x : CST.as_operator) =
  (match x with
  | `As tok -> R.Case ("As",
      (* as_custom *) token env tok
    )
  | `As_quest tok -> R.Case ("As_quest",
      (* as_quest_custom *) token env tok
    )
  | `As_bang tok -> R.Case ("As_bang",
      (* as_bang_custom *) token env tok
    )
  )

let map_line_string_content (env : env) (x : CST.line_string_content) =
  (match x with
  | `Line_str_text tok -> R.Case ("Line_str_text",
      (* pattern "[^\\\\\"]+" *) token env tok
    )
  | `Str_esca_char x -> R.Case ("Str_esca_char",
      map_str_escaped_char env x
    )
  )

let map_multi_line_string_content (env : env) (x : CST.multi_line_string_content) =
  (match x with
  | `Multi_line_str_text tok -> R.Case ("Multi_line_str_text",
      (* pattern "[^\\\\\"]+" *) token env tok
    )
  | `Str_esca_char x -> R.Case ("Str_esca_char",
      map_str_escaped_char env x
    )
  | `DQUOT tok -> R.Case ("DQUOT",
      (* "\"" *) token env tok
    )
  )

let map_bound_identifier (env : env) (x : CST.bound_identifier) =
  map_simple_identifier env x

let map_referenceable_operator (env : env) (x : CST.referenceable_operator) =
  (match x with
  | `Custom_op x -> R.Case ("Custom_op",
      map_custom_operator env x
    )
  | `Comp_op x -> R.Case ("Comp_op",
      map_comparison_operator env x
    )
  | `Addi_op x -> R.Case ("Addi_op",
      map_additive_operator env x
    )
  | `Mult_op x -> R.Case ("Mult_op",
      map_multiplicative_operator env x
    )
  | `Equa_op x -> R.Case ("Equa_op",
      map_equality_operator env x
    )
  | `Assign_and_op x -> R.Case ("Assign_and_op",
      map_assignment_and_operator env x
    )
  | `PLUSPLUS tok -> R.Case ("PLUSPLUS",
      (* "++" *) token env tok
    )
  | `DASHDASH tok -> R.Case ("DASHDASH",
      (* "--" *) token env tok
    )
  | `Bang x -> R.Case ("Bang",
      map_bang env x
    )
  | `TILDE tok -> R.Case ("TILDE",
      (* "~" *) token env tok
    )
  | `BAR tok -> R.Case ("BAR",
      (* "|" *) token env tok
    )
  | `HAT tok -> R.Case ("HAT",
      (* "^" *) token env tok
    )
  | `LTLT tok -> R.Case ("LTLT",
      (* "<<" *) token env tok
    )
  | `GTGT tok -> R.Case ("GTGT",
      (* ">>" *) token env tok
    )
  | `AMP tok -> R.Case ("AMP",
      (* "&" *) token env tok
    )
  )

let map_regex_literal (env : env) (x : CST.regex_literal) =
  (match x with
  | `Exte_regex_lit (v1, v2) -> R.Case ("Exte_regex_lit",
      let v1 = (* hash_symbol_custom *) token env v1 in
      let v2 = map_pat_dc892ba env v2 in
      R.Tuple [v1; v2]
    )
  | `Mult_regex_lit (v1, v2, v3) -> R.Case ("Mult_regex_lit",
      let v1 = (* hash_symbol_custom *) token env v1 in
      let v2 = map_pat_c3dd7cb env v2 in
      let v3 = map_pat_bfe1c73 env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Onel_regex_lit tok -> R.Case ("Onel_regex_lit",
      (* oneline_regex_literal *) token env tok
    )
  )

let map_tuple_type_item_identifier (env : env) ((v1, v2, v3) : CST.tuple_type_item_identifier) =
  let v1 =
    (match v1 with
    | Some tok -> R.Option (Some (
        (* "_" *) token env tok
      ))
    | None -> R.Option None)
  in
  let v2 = map_bound_identifier env v2 in
  let v3 = (* ":" *) token env v3 in
  R.Tuple [v1; v2; v3]

let map_precedence_group_attribute (env : env) ((v1, v2, v3) : CST.precedence_group_attribute) =
  let v1 = map_bound_identifier env v1 in
  let v2 = (* ":" *) token env v2 in
  let v3 =
    (match v3 with
    | `Simple_id x -> R.Case ("Simple_id",
        map_bound_identifier env x
      )
    | `Bool_lit x -> R.Case ("Bool_lit",
        map_boolean_literal env x
      )
    )
  in
  R.Tuple [v1; v2; v3]

let map_value_argument_label (env : env) (x : CST.value_argument_label) =
  (match x with
  | `Simple_id x -> R.Case ("Simple_id",
      map_bound_identifier env x
    )
  | `If tok -> R.Case ("If",
      (* "if" *) token env tok
    )
  | `Switch tok -> R.Case ("Switch",
      (* "switch" *) token env tok
    )
  )

let map_navigation_suffix (env : env) (x : CST.navigation_suffix) =
  (match x with
  | `Dot_choice_simple_id (v1, v2) -> R.Case ("Dot_choice_simple_id",
      let v1 = (* dot_custom *) token env v1 in
      let v2 =
        (match v2 with
        | `Simple_id x -> R.Case ("Simple_id",
            map_bound_identifier env x
          )
        | `Int_lit tok -> R.Case ("Int_lit",
            (* integer_literal *) token env tok
          )
        )
      in
      R.Tuple [v1; v2]
    )
  | `Dot_semg_ellips (v1, v2) -> R.Case ("Dot_semg_ellips",
      let v1 = (* dot_custom *) token env v1 in
      let v2 = (* "..." *) token env v2 in
      R.Tuple [v1; v2]
    )
  )

let map_suppressed_constraint (env : env) ((v1, v2) : CST.suppressed_constraint) =
  let v1 = (* "~" *) token env v1 in
  let v2 = map_bound_identifier env v2 in
  R.Tuple [v1; v2]

let map_identifier (env : env) ((v1, v2) : CST.identifier) =
  let v1 = map_bound_identifier env v1 in
  let v2 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* dot_custom *) token env v1 in
      let v2 = map_bound_identifier env v2 in
      R.Tuple [v1; v2]
    ) v2)
  in
  R.Tuple [v1; v2]

let map_non_constructor_function_decl (env : env) ((v1, v2) : CST.non_constructor_function_decl) =
  let v1 = (* "func" *) token env v1 in
  let v2 =
    (match v2 with
    | `Simple_id x -> R.Case ("Simple_id",
        map_bound_identifier env x
      )
    | `Refe_op x -> R.Case ("Refe_op",
        map_referenceable_operator env x
      )
    )
  in
  R.Tuple [v1; v2]

let map_precedence_group_attributes (env : env) (xs : CST.precedence_group_attributes) =
  R.List (List.map (map_precedence_group_attribute env) xs)

let map_availability_argument (env : env) (x : CST.availability_argument) =
  (match x with
  | `Choice_id_int_lit_rep_DOT_int_lit x -> R.Case ("Choice_id_int_lit_rep_DOT_int_lit",
      (match x with
      | `Id_int_lit_rep_DOT_int_lit (v1, v2, v3) -> R.Case ("Id_int_lit_rep_DOT_int_lit",
          let v1 = map_identifier env v1 in
          let v2 = (* integer_literal *) token env v2 in
          let v3 =
            R.List (List.map (fun (v1, v2) ->
              let v1 = (* "." *) token env v1 in
              let v2 = (* integer_literal *) token env v2 in
              R.Tuple [v1; v2]
            ) v3)
          in
          R.Tuple [v1; v2; v3]
        )
      | `STAR tok -> R.Case ("STAR",
          (* "*" *) token env tok
        )
      )
    )
  | `Semg_ellips tok -> R.Case ("Semg_ellips",
      (* "..." *) token env tok
    )
  )

let map_precedence_group_declaration (env : env) ((v1, v2, v3, v4, v5) : CST.precedence_group_declaration) =
  let v1 = (* "precedencegroup" *) token env v1 in
  let v2 = map_bound_identifier env v2 in
  let v3 = (* "{" *) token env v3 in
  let v4 =
    (match v4 with
    | Some x -> R.Option (Some (
        map_precedence_group_attributes env x
      ))
    | None -> R.Option None)
  in
  let v5 = (* "}" *) token env v5 in
  R.Tuple [v1; v2; v3; v4; v5]

let rec map_annotated_inheritance_specifier (env : env) ((v1, v2) : CST.annotated_inheritance_specifier) =
  let v1 = R.List (List.map (map_attribute env) v1) in
  let v2 = map_inheritance_specifier env v2 in
  R.Tuple [v1; v2]

and map_anon_choice_dire_8105695 (env : env) (x : CST.anon_choice_dire_8105695) =
  (match x with
  | `Dire x -> R.Case ("Dire",
      map_directive env x
    )
  | `Diag x -> R.Case ("Diag",
      map_diagnostic env x
    )
  )

and map_anon_choice_navi_type_exp_28fd4ee (env : env) (x : CST.anon_choice_navi_type_exp_28fd4ee) =
  (match x with
  | `Navi_type_exp x -> R.Case ("Navi_type_exp",
      map_navigable_type_expression env x
    )
  | `Exp x -> R.Case ("Exp",
      map_directly_assignable_expression env x
    )
  | `Paren_type x -> R.Case ("Paren_type",
      map_parenthesized_type env x
    )
  )

and map_anon_choice_prot_member_decl_1a989c9 (env : env) (x : CST.anon_choice_prot_member_decl_1a989c9) =
  (match x with
  | `Prot_member_decl x -> R.Case ("Prot_member_decl",
      map_protocol_member_declaration env x
    )
  | `Dire x -> R.Case ("Dire",
      map_directive env x
    )
  )

and map_anon_choice_throws_clause_02977fc (env : env) (x : CST.anon_choice_throws_clause_02977fc) =
  (match x with
  | `Throws_clause x -> R.Case ("Throws_clause",
      map_throws_clause env x
    )
  | `Throws x -> R.Case ("Throws",
      map_throws env x
    )
  )

and map_anon_choice_type_2a7d980 (env : env) (x : CST.anon_choice_type_2a7d980) =
  (match x with
  | `Type x -> R.Case ("Type",
      map_type_ env x
    )
  | `Int_lit tok -> R.Case ("Int_lit",
      (* integer_literal *) token env tok
    )
  )

and map_anon_choice_type_level_decl_7dd28d1 (env : env) (x : CST.anon_choice_type_level_decl_7dd28d1) =
  (match x with
  | `Type_level_decl x -> R.Case ("Type_level_decl",
      map_type_level_declaration env x
    )
  | `Dire x -> R.Case ("Dire",
      map_directive env x
    )
  )

and map_anon_opt_arrow_op_opt_param_modifs_poss_impl_unwr_type_5f1bf49 (env : env) (opt : CST.anon_opt_arrow_op_opt_param_modifs_poss_impl_unwr_type_5f1bf49) =
  (match opt with
  | Some (v1, v2, v3) -> R.Option (Some (
      let v1 = (* arrow_operator_custom *) token env v1 in
      let v2 =
        (match v2 with
        | Some x -> R.Option (Some (
            map_parameter_modifiers env x
          ))
        | None -> R.Option None)
      in
      let v3 = map_possibly_implicitly_unwrapped_type env v3 in
      R.Tuple [v1; v2; v3]
    ))
  | None -> R.Option None)

and map_anon_rep_choice_dire_opt_semi_0223c1c (env : env) (xs : CST.anon_rep_choice_dire_opt_semi_0223c1c) =
  R.List (List.map (fun (v1, v2) ->
    let v1 = map_anon_choice_dire_8105695 env v1 in
    let v2 =
      (match v2 with
      | Some x -> R.Option (Some (
          map_semi env x
        ))
      | None -> R.Option None)
    in
    R.Tuple [v1; v2]
  ) xs)

and map_array_type (env : env) (x : CST.array_type) =
  (match x with
  | `Choice_LBRACK_type_RBRACK x -> R.Case ("Choice_LBRACK_type_RBRACK",
      (match x with
      | `LBRACK_type_RBRACK (v1, v2, v3) -> R.Case ("LBRACK_type_RBRACK",
          let v1 = (* "[" *) token env v1 in
          let v2 = map_type_ env v2 in
          let v3 = (* "]" *) token env v3 in
          R.Tuple [v1; v2; v3]
        )
      | `LBRACK_choice_int_lit_of_type_RBRACK (v1, v2, v3, v4, v5) -> R.Case ("LBRACK_choice_int_lit_of_type_RBRACK",
          let v1 = (* "[" *) token env v1 in
          let v2 =
            (match v2 with
            | `Int_lit tok -> R.Case ("Int_lit",
                (* integer_literal *) token env tok
              )
            | `Simple_id x -> R.Case ("Simple_id",
                map_bound_identifier env x
              )
            )
          in
          let v3 = (* "of" *) token env v3 in
          let v4 = map_type_ env v4 in
          let v5 = (* "]" *) token env v5 in
          R.Tuple [v1; v2; v3; v4; v5]
        )
      )
    )
  | `LBRACK_semg_ellips_of_type_RBRACK (v1, v2, v3, v4, v5) -> R.Case ("LBRACK_semg_ellips_of_type_RBRACK",
      let v1 = (* "[" *) token env v1 in
      let v2 = (* "..." *) token env v2 in
      let v3 = (* "of" *) token env v3 in
      let v4 = map_type_ env v4 in
      let v5 = (* "]" *) token env v5 in
      R.Tuple [v1; v2; v3; v4; v5]
    )
  )

and map_assignment (env : env) ((v1, v2, v3) : CST.assignment) =
  let v1 = map_directly_assignable_expression env v1 in
  let v2 = map_assignment_and_operator env v2 in
  let v3 = map_directly_assignable_expression env v3 in
  R.Tuple [v1; v2; v3]

and map_associatedtype_declaration (env : env) ((v1, v2, v3, v4, v5, v6) : CST.associatedtype_declaration) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = (* "associatedtype" *) token env v2 in
  let v3 = map_bound_identifier env v3 in
  let v4 =
    (match v4 with
    | Some (v1, v2) -> R.Option (Some (
        let v1 = (* ":" *) token env v1 in
        let v2 = map_type_ env v2 in
        R.Tuple [v1; v2]
      ))
    | None -> R.Option None)
  in
  let v5 =
    (match v5 with
    | Some x -> R.Option (Some (
        map_type_constraints env x
      ))
    | None -> R.Option None)
  in
  let v6 =
    (match v6 with
    | Some (v1, v2) -> R.Option (Some (
        let v1 = (* eq_custom *) token env v1 in
        let v2 = map_type_ env v2 in
        R.Tuple [v1; v2]
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3; v4; v5; v6]

and map_attribute (env : env) ((v1, v2, v3) : CST.attribute) =
  let v1 = (* "@" *) token env v1 in
  let v2 = map_user_type env v2 in
  let v3 =
    (match v3 with
    | Some (v1, v2, v3) -> R.Option (Some (
        let v1 = (* "(" *) token env v1 in
        let v2 =
          (match v2 with
          | Some (v1, v2, v3) -> R.Option (Some (
              let v1 = map_attribute_argument env v1 in
              let v2 =
                R.List (List.map (fun (v1, v2) ->
                  let v1 = (* "," *) token env v1 in
                  let v2 = map_attribute_argument env v2 in
                  R.Tuple [v1; v2]
                ) v2)
              in
              let v3 =
                (match v3 with
                | Some tok -> R.Option (Some (
                    (* "," *) token env tok
                  ))
                | None -> R.Option None)
              in
              R.Tuple [v1; v2; v3]
            ))
          | None -> R.Option None)
        in
        let v3 = (* ")" *) token env v3 in
        R.Tuple [v1; v2; v3]
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3]

and map_attribute_argument (env : env) (x : CST.attribute_argument) =
  (match x with
  | `Simple_id_COLON_exp (v1, v2, v3) -> R.Case ("Simple_id_COLON_exp",
      let v1 = map_bound_identifier env v1 in
      let v2 = (* ":" *) token env v2 in
      let v3 = map_directly_assignable_expression env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Exp x -> R.Case ("Exp",
      map_directly_assignable_expression env x
    )
  | `Rep1_simple_id_COLON xs -> R.Case ("Rep1_simple_id_COLON",
      R.List (List.map (fun (v1, v2) ->
        let v1 = map_bound_identifier env v1 in
        let v2 = (* ":" *) token env v2 in
        R.Tuple [v1; v2]
      ) xs)
    )
  | `Rep1_simple_id_int_lit_rep_DOT_int_lit (v1, v2, v3) -> R.Case ("Rep1_simple_id_int_lit_rep_DOT_int_lit",
      let v1 = R.List (List.map (map_bound_identifier env) v1) in
      let v2 = (* integer_literal *) token env v2 in
      let v3 =
        R.List (List.map (fun (v1, v2) ->
          let v1 = (* "." *) token env v1 in
          let v2 = (* integer_literal *) token env v2 in
          R.Tuple [v1; v2]
        ) v3)
      in
      R.Tuple [v1; v2; v3]
    )
  | `Simple_id_COLON_rep1_simple_id_int_lit_rep_DOT_int_lit (v1, v2, v3, v4, v5) -> R.Case ("Simple_id_COLON_rep1_simple_id_int_lit_rep_DOT_int_lit",
      let v1 = map_bound_identifier env v1 in
      let v2 = (* ":" *) token env v2 in
      let v3 = R.List (List.map (map_bound_identifier env) v3) in
      let v4 = (* integer_literal *) token env v4 in
      let v5 =
        R.List (List.map (fun (v1, v2) ->
          let v1 = (* "." *) token env v1 in
          let v2 = (* integer_literal *) token env v2 in
          R.Tuple [v1; v2]
        ) v5)
      in
      R.Tuple [v1; v2; v3; v4; v5]
    )
  )

and map_await_expression (env : env) ((v1, v2) : CST.await_expression) =
  let v1 = (* "await" *) token env v1 in
  let v2 =
    (match v2 with
    | `Exp x -> R.Case ("Exp",
        map_directly_assignable_expression env x
      )
    | `Call_exp x -> R.Case ("Call_exp",
        map_call_expression env x
      )
    | `Unsafe_exp x -> R.Case ("Unsafe_exp",
        map_unsafe_expression env x
      )
    | `Tern_exp x -> R.Case ("Tern_exp",
        map_ternary_expression env x
      )
    )
  in
  R.Tuple [v1; v2]

and map_basic_literal (env : env) (x : CST.basic_literal) =
  (match x with
  | `Int_lit tok -> R.Case ("Int_lit",
      (* integer_literal *) token env tok
    )
  | `Hex_lit tok -> R.Case ("Hex_lit",
      (* hex_literal *) token env tok
    )
  | `Oct_lit tok -> R.Case ("Oct_lit",
      (* oct_literal *) token env tok
    )
  | `Bin_lit tok -> R.Case ("Bin_lit",
      (* bin_literal *) token env tok
    )
  | `Real_lit tok -> R.Case ("Real_lit",
      (* real_literal *) token env tok
    )
  | `Bool_lit x -> R.Case ("Bool_lit",
      map_boolean_literal env x
    )
  | `Str_lit x -> R.Case ("Str_lit",
      map_string_literal env x
    )
  | `Regex_lit x -> R.Case ("Regex_lit",
      map_regex_literal env x
    )
  | `Nil_lit tok -> R.Case ("Nil_lit",
      (* "nil" *) token env tok
    )
  )

and map_binary_expression (env : env) (x : CST.binary_expression) =
  (match x with
  | `Mult_exp (v1, v2, v3) -> R.Case ("Mult_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = map_multiplicative_operator env v2 in
      let v3 = map_directly_assignable_expression env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Addi_exp (v1, v2, v3) -> R.Case ("Addi_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = map_additive_operator env v2 in
      let v3 = map_directly_assignable_expression env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Range_exp (v1, v2, v3) -> R.Case ("Range_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = map_range_operator env v2 in
      let v3 = map_expr_hack_at_ternary_binary_suffix env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Infix_exp (v1, v2, v3) -> R.Case ("Infix_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = map_custom_operator env v2 in
      let v3 = map_expr_hack_at_ternary_binary_suffix env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Nil_coal_exp (v1, v2, v3) -> R.Case ("Nil_coal_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 =
        (* nil_coalescing_operator_custom *) token env v2
      in
      let v3 = map_expr_hack_at_ternary_binary_suffix env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Check_exp (v1, v2, v3) -> R.Case ("Check_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = (* "is" *) token env v2 in
      let v3 = map_type_ env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Equa_exp (v1, v2, v3) -> R.Case ("Equa_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = map_equality_operator env v2 in
      let v3 = map_expr_hack_at_ternary_binary_suffix env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Comp_exp (v1, v2, v3) -> R.Case ("Comp_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = map_comparison_operator env v2 in
      let v3 = map_expr_hack_at_ternary_binary_suffix env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Conj_exp (v1, v2, v3) -> R.Case ("Conj_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = (* conjunction_operator_custom *) token env v2 in
      let v3 = map_expr_hack_at_ternary_binary_suffix env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Disj_exp (v1, v2, v3) -> R.Case ("Disj_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = (* disjunction_operator_custom *) token env v2 in
      let v3 = map_expr_hack_at_ternary_binary_suffix env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Bitw_oper (v1, v2, v3) -> R.Case ("Bitw_oper",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = map_bitwise_binary_operator env v2 in
      let v3 = map_expr_hack_at_ternary_binary_suffix env v3 in
      R.Tuple [v1; v2; v3]
    )
  )

and map_binding_kind_and_pattern (env : env) ((v1, v2) : CST.binding_kind_and_pattern) =
  let v1 = map_possibly_async_binding_pattern_kind env v1 in
  let v2 = map_no_expr_pattern_already_bound env v2 in
  R.Tuple [v1; v2]

and map_binding_pattern (env : env) ((v1, v2, v3) : CST.binding_pattern) =
  let v1 =
    (match v1 with
    | Some tok -> R.Option (Some (
        (* "case" *) token env tok
      ))
    | None -> R.Option None)
  in
  let v2 = map_value_binding_pattern env v2 in
  let v3 = map_no_expr_pattern_already_bound env v3 in
  R.Tuple [v1; v2; v3]

and map_binding_pattern_no_expr (env : env) ((v1, v2) : CST.binding_pattern_no_expr) =
  let v1 =
    (match v1 with
    | `Univ_allo_pat x -> R.Case ("Univ_allo_pat",
        map_universally_allowed_pattern env x
      )
    | `Bind_pat x -> R.Case ("Bind_pat",
        map_binding_pattern env x
      )
    | `Bound_id x -> R.Case ("Bound_id",
        map_bound_identifier env x
      )
    )
  in
  let v2 =
    (match v2 with
    | Some tok -> R.Option (Some (
        (* "?" *) token env tok
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2]

and map_binding_pattern_with_expr (env : env) ((v1, v2) : CST.binding_pattern_with_expr) =
  let v1 =
    (match v1 with
    | `Univ_allo_pat x -> R.Case ("Univ_allo_pat",
        map_universally_allowed_pattern env x
      )
    | `Bind_pat x -> R.Case ("Bind_pat",
        map_binding_pattern env x
      )
    | `Exp x -> R.Case ("Exp",
        map_directly_assignable_expression env x
      )
    )
  in
  let v2 =
    (match v2 with
    | Some tok -> R.Option (Some (
        (* "?" *) token env tok
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2]

and map_block (env : env) ((v1, v2, v3) : CST.block) =
  let v1 = (* "{" *) token env v1 in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_statements env x
      ))
    | None -> R.Option None)
  in
  let v3 = (* "}" *) token env v3 in
  R.Tuple [v1; v2; v3]

and map_bodyless_function_declaration (env : env) ((v1, v2, v3) : CST.bodyless_function_declaration) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 =
    (match v2 with
    | Some tok -> R.Option (Some (
        (* "class" *) token env tok
      ))
    | None -> R.Option None)
  in
  let v3 =
    map_modifierless_function_declaration_no_body env v3
  in
  R.Tuple [v1; v2; v3]

and map_bracket_qualified_type (env : env) ((v1, v2) : CST.bracket_qualified_type) =
  let v1 =
    (match v1 with
    | `Array_type x -> R.Case ("Array_type",
        map_array_type env x
      )
    | `Dict_type x -> R.Case ("Dict_type",
        map_dictionary_type env x
      )
    )
  in
  let v2 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "." *) token env v1 in
      let v2 = map_bound_identifier env v2 in
      R.Tuple [v1; v2]
    ) v2)
  in
  R.Tuple [v1; v2]

and map_call_expression (env : env) ((v1, v2) : CST.call_expression) =
  let v1 = map_directly_assignable_expression env v1 in
  let v2 = map_call_suffix env v2 in
  R.Tuple [v1; v2]

and map_call_suffix (env : env) (x : CST.call_suffix) =
  (match x with
  | `Value_args x -> R.Case ("Value_args",
      map_expr_hack_at_ternary_binary_call_suffix env x
    )
  | `Fn_call_lambda_args x -> R.Case ("Fn_call_lambda_args",
      map_fn_call_lambda_arguments env x
    )
  | `Value_args_fn_call_lambda_args (v1, v2) -> R.Case ("Value_args_fn_call_lambda_args",
      let v1 =
        map_expr_hack_at_ternary_binary_call_suffix env v1
      in
      let v2 = map_fn_call_lambda_arguments env v2 in
      R.Tuple [v1; v2]
    )
  )

and map_capture_list (env : env) ((v1, v2, v3, v4, v5) : CST.capture_list) =
  let v1 = (* "[" *) token env v1 in
  let v2 = map_capture_list_item env v2 in
  let v3 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "," *) token env v1 in
      let v2 = map_capture_list_item env v2 in
      R.Tuple [v1; v2]
    ) v3)
  in
  let v4 =
    (match v4 with
    | Some tok -> R.Option (Some (
        (* "," *) token env tok
      ))
    | None -> R.Option None)
  in
  let v5 = (* "]" *) token env v5 in
  R.Tuple [v1; v2; v3; v4; v5]

and map_capture_list_item (env : env) (x : CST.capture_list_item) =
  (match x with
  | `Self_exp tok -> R.Case ("Self_exp",
      (* "self" *) token env tok
    )
  | `Opt_owne_modi_simple_id_opt_equal_sign_exp (v1, v2, v3) -> R.Case ("Opt_owne_modi_simple_id_opt_equal_sign_exp",
      let v1 =
        (match v1 with
        | Some x -> R.Option (Some (
            map_ownership_modifier env x
          ))
        | None -> R.Option None)
      in
      let v2 = map_bound_identifier env v2 in
      let v3 =
        (match v3 with
        | Some x -> R.Option (Some (
            map_expression_without_willset_didset env x
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2; v3]
    )
  )

and map_catch_block (env : env) ((v1, v2, v3, v4) : CST.catch_block) =
  let v1 = (* catch_keyword *) token env v1 in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_binding_pattern_no_expr env x
      ))
    | None -> R.Option None)
  in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_where_clause env x
      ))
    | None -> R.Option None)
  in
  let v4 = map_function_body env v4 in
  R.Tuple [v1; v2; v3; v4]

and map_class_body (env : env) ((v1, v2, v3) : CST.class_body) =
  let v1 = (* "{" *) token env v1 in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_class_member_declarations env x
      ))
    | None -> R.Option None)
  in
  let v3 = (* "}" *) token env v3 in
  R.Tuple [v1; v2; v3]

and map_class_declaration (env : env) ((v1, v2) : CST.class_declaration) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = map_modifierless_class_declaration env v2 in
  R.Tuple [v1; v2]

and map_class_member_declarations (env : env) ((v1, v2, v3) : CST.class_member_declarations) =
  let v1 = map_anon_choice_type_level_decl_7dd28d1 env v1 in
  let v2 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = map_class_member_separator env v1 in
      let v2 = map_anon_choice_type_level_decl_7dd28d1 env v2 in
      R.Tuple [v1; v2]
    ) v2)
  in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_class_member_separator env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3]

and map_compilation_condition (env : env) (x : CST.compilation_condition) =
  (match x with
  | `Choice_os_LPAR_simple_id_RPAR x -> R.Case ("Choice_os_LPAR_simple_id_RPAR",
      (match x with
      | `Os_LPAR_simple_id_RPAR (v1, v2, v3, v4) -> R.Case ("Os_LPAR_simple_id_RPAR",
          let v1 = (* "os" *) token env v1 in
          let v2 = (* "(" *) token env v2 in
          let v3 = map_bound_identifier env v3 in
          let v4 = (* ")" *) token env v4 in
          R.Tuple [v1; v2; v3; v4]
        )
      | `Arch_LPAR_simple_id_RPAR (v1, v2, v3, v4) -> R.Case ("Arch_LPAR_simple_id_RPAR",
          let v1 = (* "arch" *) token env v1 in
          let v2 = (* "(" *) token env v2 in
          let v3 = map_bound_identifier env v3 in
          let v4 = (* ")" *) token env v4 in
          R.Tuple [v1; v2; v3; v4]
        )
      | `Swift_LPAR_comp_op_int_lit_rep_DOT_int_lit_RPAR (v1, v2, v3, v4, v5, v6) -> R.Case ("Swift_LPAR_comp_op_int_lit_rep_DOT_int_lit_RPAR",
          let v1 = (* "swift" *) token env v1 in
          let v2 = (* "(" *) token env v2 in
          let v3 = map_comparison_operator env v3 in
          let v4 = (* integer_literal *) token env v4 in
          let v5 =
            R.List (List.map (fun (v1, v2) ->
              let v1 = (* "." *) token env v1 in
              let v2 = (* integer_literal *) token env v2 in
              R.Tuple [v1; v2]
            ) v5)
          in
          let v6 = (* ")" *) token env v6 in
          R.Tuple [v1; v2; v3; v4; v5; v6]
        )
      | `Comp_LPAR_comp_op_int_lit_rep_DOT_int_lit_RPAR (v1, v2, v3, v4, v5, v6) -> R.Case ("Comp_LPAR_comp_op_int_lit_rep_DOT_int_lit_RPAR",
          let v1 = (* "compiler" *) token env v1 in
          let v2 = (* "(" *) token env v2 in
          let v3 = map_comparison_operator env v3 in
          let v4 = (* integer_literal *) token env v4 in
          let v5 =
            R.List (List.map (fun (v1, v2) ->
              let v1 = (* "." *) token env v1 in
              let v2 = (* integer_literal *) token env v2 in
              R.Tuple [v1; v2]
            ) v5)
          in
          let v6 = (* ")" *) token env v6 in
          R.Tuple [v1; v2; v3; v4; v5; v6]
        )
      | `CanI_LPAR_simple_id_rep_DOT_simple_id_RPAR (v1, v2, v3, v4, v5) -> R.Case ("CanI_LPAR_simple_id_rep_DOT_simple_id_RPAR",
          let v1 = (* "canImport" *) token env v1 in
          let v2 = (* "(" *) token env v2 in
          let v3 = map_bound_identifier env v3 in
          let v4 =
            R.List (List.map (fun (v1, v2) ->
              let v1 = (* "." *) token env v1 in
              let v2 = map_bound_identifier env v2 in
              R.Tuple [v1; v2]
            ) v4)
          in
          let v5 = (* ")" *) token env v5 in
          R.Tuple [v1; v2; v3; v4; v5]
        )
      | `Targ_LPAR_simple_id_RPAR (v1, v2, v3, v4) -> R.Case ("Targ_LPAR_simple_id_RPAR",
          let v1 = (* "targetEnvironment" *) token env v1 in
          let v2 = (* "(" *) token env v2 in
          let v3 = map_bound_identifier env v3 in
          let v4 = (* ")" *) token env v4 in
          R.Tuple [v1; v2; v3; v4]
        )
      | `Bool_lit x -> R.Case ("Bool_lit",
          map_boolean_literal env x
        )
      | `Simple_id x -> R.Case ("Simple_id",
          map_bound_identifier env x
        )
      | `LPAR_comp_cond_RPAR (v1, v2, v3) -> R.Case ("LPAR_comp_cond_RPAR",
          let v1 = (* "(" *) token env v1 in
          let v2 = map_compilation_condition env v2 in
          let v3 = (* ")" *) token env v3 in
          R.Tuple [v1; v2; v3]
        )
      | `BANG_comp_cond (v1, v2) -> R.Case ("BANG_comp_cond",
          let v1 = (* "!" *) token env v1 in
          let v2 = map_compilation_condition env v2 in
          R.Tuple [v1; v2]
        )
      | `Comp_cond_conj_op_comp_cond (v1, v2, v3) -> R.Case ("Comp_cond_conj_op_comp_cond",
          let v1 = map_compilation_condition env v1 in
          let v2 = (* conjunction_operator_custom *) token env v2 in
          let v3 = map_compilation_condition env v3 in
          R.Tuple [v1; v2; v3]
        )
      | `Comp_cond_disj_op_comp_cond (v1, v2, v3) -> R.Case ("Comp_cond_disj_op_comp_cond",
          let v1 = map_compilation_condition env v1 in
          let v2 = (* disjunction_operator_custom *) token env v2 in
          let v3 = map_compilation_condition env v3 in
          R.Tuple [v1; v2; v3]
        )
      )
    )
  | `Choice_hasF_LPAR_simple_id_RPAR (v1, v2, v3, v4) -> R.Case ("Choice_hasF_LPAR_simple_id_RPAR",
      let v1 =
        (match v1 with
        | `HasF tok -> R.Case ("HasF",
            (* "hasFeature" *) token env tok
          )
        | `HasA tok -> R.Case ("HasA",
            (* "hasAttribute" *) token env tok
          )
        | `X__runt tok -> R.Case ("X__runt",
            (* "_runtime" *) token env tok
          )
        | `X__endian tok -> R.Case ("X__endian",
            (* "_endian" *) token env tok
          )
        | `X__ptra tok -> R.Case ("X__ptra",
            (* "_ptrauth" *) token env tok
          )
        )
      in
      let v2 = (* "(" *) token env v2 in
      let v3 = map_bound_identifier env v3 in
      let v4 = (* ")" *) token env v4 in
      R.Tuple [v1; v2; v3; v4]
    )
  | `CanI_LPAR_simple_id_rep_DOT_simple_id_COMMA_choice__vers_COLON_choice_comp_module_vers_RPAR (v1, v2, v3, v4, v5, v6, v7, v8, v9) -> R.Case ("CanI_LPAR_simple_id_rep_DOT_simple_id_COMMA_choice__vers_COLON_choice_comp_module_vers_RPAR",
      let v1 = (* "canImport" *) token env v1 in
      let v2 = (* "(" *) token env v2 in
      let v3 = map_bound_identifier env v3 in
      let v4 =
        R.List (List.map (fun (v1, v2) ->
          let v1 = (* "." *) token env v1 in
          let v2 = map_bound_identifier env v2 in
          R.Tuple [v1; v2]
        ) v4)
      in
      let v5 = (* "," *) token env v5 in
      let v6 =
        (match v6 with
        | `X__vers tok -> R.Case ("X__vers",
            (* "_version" *) token env tok
          )
        | `X__unde tok -> R.Case ("X__unde",
            (* "_underlyingVersion" *) token env tok
          )
        )
      in
      let v7 = (* ":" *) token env v7 in
      let v8 =
        (match v8 with
        | `Comp_module_vers tok -> R.Case ("Comp_module_vers",
            (* compilation_module_version *) token env tok
          )
        | `Str_lit x -> R.Case ("Str_lit",
            map_string_literal env x
          )
        )
      in
      let v9 = (* ")" *) token env v9 in
      R.Tuple [v1; v2; v3; v4; v5; v6; v7; v8; v9]
    )
  )

and map_computed_getter (env : env) ((v1, v2, v3) : CST.computed_getter) =
  let v1 = R.List (List.map (map_attribute env) v1) in
  let v2 = map_getter_specifier env v2 in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_function_body env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3]

and map_computed_modify (env : env) ((v1, v2, v3) : CST.computed_modify) =
  let v1 = R.List (List.map (map_attribute env) v1) in
  let v2 = map_modify_specifier env v2 in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_function_body env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3]

and map_computed_property (env : env) ((v1, v2, v3) : CST.computed_property) =
  let v1 = (* "{" *) token env v1 in
  let v2 =
    (match v2 with
    | `Opt_stmts opt -> R.Case ("Opt_stmts",
        (match opt with
        | Some x -> R.Option (Some (
            map_statements env x
          ))
        | None -> R.Option None)
      )
    | `Rep_choice_dire_opt_semi_choice_comp_getter_opt_semi_rep_choice_comp_getter_opt_semi (v1, v2, v3, v4) -> R.Case ("Rep_choice_dire_opt_semi_choice_comp_getter_opt_semi_rep_choice_comp_getter_opt_semi",
        let v1 = map_anon_rep_choice_dire_opt_semi_0223c1c env v1 in
        let v2 =
          (match v2 with
          | `Comp_getter x -> R.Case ("Comp_getter",
              map_computed_getter env x
            )
          | `Comp_setter x -> R.Case ("Comp_setter",
              map_computed_setter env x
            )
          | `Comp_modify x -> R.Case ("Comp_modify",
              map_computed_modify env x
            )
          )
        in
        let v3 =
          (match v3 with
          | Some x -> R.Option (Some (
              map_semi env x
            ))
          | None -> R.Option None)
        in
        let v4 =
          R.List (List.map (fun (v1, v2) ->
            let v1 =
              (match v1 with
              | `Comp_getter x -> R.Case ("Comp_getter",
                  map_computed_getter env x
                )
              | `Comp_setter x -> R.Case ("Comp_setter",
                  map_computed_setter env x
                )
              | `Comp_modify x -> R.Case ("Comp_modify",
                  map_computed_modify env x
                )
              | `Dire x -> R.Case ("Dire",
                  map_directive env x
                )
              | `Diag x -> R.Case ("Diag",
                  map_diagnostic env x
                )
              )
            in
            let v2 =
              (match v2 with
              | Some x -> R.Option (Some (
                  map_semi env x
                ))
              | None -> R.Option None)
            in
            R.Tuple [v1; v2]
          ) v4)
        in
        R.Tuple [v1; v2; v3; v4]
      )
    )
  in
  let v3 = (* "}" *) token env v3 in
  R.Tuple [v1; v2; v3]

and map_computed_setter (env : env) ((v1, v2, v3, v4) : CST.computed_setter) =
  let v1 = R.List (List.map (map_attribute env) v1) in
  let v2 = map_setter_specifier env v2 in
  let v3 =
    (match v3 with
    | Some (v1, v2, v3) -> R.Option (Some (
        let v1 = (* "(" *) token env v1 in
        let v2 = map_bound_identifier env v2 in
        let v3 = (* ")" *) token env v3 in
        R.Tuple [v1; v2; v3]
      ))
    | None -> R.Option None)
  in
  let v4 =
    (match v4 with
    | Some x -> R.Option (Some (
        map_function_body env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3; v4]

and map_constrained_type (env : env) (x : CST.constrained_type) =
  (match x with
  | `Id x -> R.Case ("Id",
      map_identifier env x
    )
  | `Unan_type_opt_DOT_simple_id_rep_DOT_simple_id (v1, v2) -> R.Case ("Unan_type_opt_DOT_simple_id_rep_DOT_simple_id",
      let v1 = map_unannotated_type env v1 in
      let v2 =
        (match v2 with
        | Some (v1, v2, v3) -> R.Option (Some (
            let v1 = (* "." *) token env v1 in
            let v2 = map_bound_identifier env v2 in
            let v3 =
              R.List (List.map (fun (v1, v2) ->
                let v1 = (* "." *) token env v1 in
                let v2 = map_bound_identifier env v2 in
                R.Tuple [v1; v2]
              ) v3)
            in
            R.Tuple [v1; v2; v3]
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2]
    )
  )

and map_constructor_suffix (env : env) (x : CST.constructor_suffix) =
  (match x with
  | `Cons_value_args x -> R.Case ("Cons_value_args",
      map_constructor_value_arguments env x
    )
  | `Fn_call_lambda_args x -> R.Case ("Fn_call_lambda_args",
      map_fn_call_lambda_arguments env x
    )
  | `Cons_value_args_fn_call_lambda_args (v1, v2) -> R.Case ("Cons_value_args_fn_call_lambda_args",
      let v1 = map_constructor_value_arguments env v1 in
      let v2 = map_fn_call_lambda_arguments env v2 in
      R.Tuple [v1; v2]
    )
  )

and map_constructor_value_arguments (env : env) ((v1, v2, v3) : CST.constructor_value_arguments) =
  let v1 = (* "(" *) token env v1 in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_interpolation_contents env x
      ))
    | None -> R.Option None)
  in
  let v3 = (* ")" *) token env v3 in
  R.Tuple [v1; v2; v3]

and map_control_transfer_statement (env : env) (x : CST.control_transfer_statement) =
  (match x with
  | `Throw_stmt x -> R.Case ("Throw_stmt",
      map_throw_statement env x
    )
  | `Opti_valu_cont_kw_opt_exp (v1, v2) -> R.Case ("Opti_valu_cont_kw_opt_exp",
      let v1 = map_optionally_valueful_control_keyword env v1 in
      let v2 =
        (match v2 with
        | Some x -> R.Option (Some (
            map_directly_assignable_expression env x
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2]
    )
  )

and map_deinit_declaration (env : env) ((v1, v2, v3) : CST.deinit_declaration) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = (* "deinit" *) token env v2 in
  let v3 = map_function_body env v3 in
  R.Tuple [v1; v2; v3]

and map_deprecated_operator_declaration_body (env : env) ((v1, v2, v3) : CST.deprecated_operator_declaration_body) =
  let v1 = (* "{" *) token env v1 in
  let v2 =
    R.List (List.map (fun x ->
      (match x with
      | `Simple_id x -> R.Case ("Simple_id",
          map_bound_identifier env x
        )
      | `Basic_lit x -> R.Case ("Basic_lit",
          map_basic_literal env x
        )
      )
    ) v2)
  in
  let v3 = (* "}" *) token env v3 in
  R.Tuple [v1; v2; v3]

and map_dictionary_literal_item (env : env) ((v1, v2, v3) : CST.dictionary_literal_item) =
  let v1 = map_directly_assignable_expression env v1 in
  let v2 = (* ":" *) token env v2 in
  let v3 = map_directly_assignable_expression env v3 in
  R.Tuple [v1; v2; v3]

and map_dictionary_type (env : env) ((v1, v2, v3, v4, v5) : CST.dictionary_type) =
  let v1 = (* "[" *) token env v1 in
  let v2 = map_type_ env v2 in
  let v3 = (* ":" *) token env v3 in
  let v4 = map_type_ env v4 in
  let v5 = (* "]" *) token env v5 in
  R.Tuple [v1; v2; v3; v4; v5]

and map_didset_clause (env : env) ((v1, v2, v3, v4) : CST.didset_clause) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = (* "didSet" *) token env v2 in
  let v3 =
    (match v3 with
    | Some (v1, v2, v3) -> R.Option (Some (
        let v1 = (* "(" *) token env v1 in
        let v2 = map_bound_identifier env v2 in
        let v3 = (* ")" *) token env v3 in
        R.Tuple [v1; v2; v3]
      ))
    | None -> R.Option None)
  in
  let v4 = map_function_body env v4 in
  R.Tuple [v1; v2; v3; v4]

and map_direct_or_indirect_binding (env : env) ((v1, v2) : CST.direct_or_indirect_binding) =
  let v1 =
    (match v1 with
    | `Bind_kind_and_pat x -> R.Case ("Bind_kind_and_pat",
        map_binding_kind_and_pattern env x
      )
    | `Case_bind_pat_no_expr (v1, v2) -> R.Case ("Case_bind_pat_no_expr",
        let v1 = (* "case" *) token env v1 in
        let v2 = map_binding_pattern_no_expr env v2 in
        R.Tuple [v1; v2]
      )
    )
  in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_type_annotation env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2]

and map_directive (env : env) (x : CST.directive) =
  (match x with
  | `Dire_if_comp_cond (v1, v2) -> R.Case ("Dire_if_comp_cond",
      let v1 = (* directive_if *) token env v1 in
      let v2 = map_compilation_condition env v2 in
      R.Tuple [v1; v2]
    )
  | `Dire_elseif_comp_cond (v1, v2) -> R.Case ("Dire_elseif_comp_cond",
      let v1 = (* directive_elseif *) token env v1 in
      let v2 = map_compilation_condition env v2 in
      R.Tuple [v1; v2]
    )
  | `Dire_else v1 -> R.Case ("Dire_else",
      (* directive_else *) token env v1
    )
  | `Dire_endif v1 -> R.Case ("Dire_endif",
      (* directive_endif *) token env v1
    )
  )

and map_directly_assignable_expression (env : env) (x : CST.directly_assignable_expression) =
  map_expression env x

and map_do_statement (env : env) ((v1, v2, v3, v4) : CST.do_statement) =
  let v1 = (* "do" *) token env v1 in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_anon_choice_throws_clause_02977fc env x
      ))
    | None -> R.Option None)
  in
  let v3 = map_function_body env v3 in
  let v4 = R.List (List.map (map_catch_block env) v4) in
  R.Tuple [v1; v2; v3; v4]

and map_else_options (env : env) (x : CST.else_options) =
  (match x with
  | `Blk x -> R.Case ("Blk",
      map_function_body env x
    )
  | `If_stmt x -> R.Case ("If_stmt",
      map_if_statement env x
    )
  )

and map_enum_class_body (env : env) ((v1, v2, v3) : CST.enum_class_body) =
  let v1 = (* "{" *) token env v1 in
  let v2 =
    R.List (List.map (fun x ->
      (match x with
      | `Enum_entry x -> R.Case ("Enum_entry",
          map_enum_entry env x
        )
      | `Type_level_decl x -> R.Case ("Type_level_decl",
          map_type_level_declaration env x
        )
      | `Dire x -> R.Case ("Dire",
          map_directive env x
        )
      )
    ) v2)
  in
  let v3 = (* "}" *) token env v3 in
  R.Tuple [v1; v2; v3]

and map_enum_entry (env : env) ((v1, v2, v3, v4, v5, v6, v7) : CST.enum_entry) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 =
    (match v2 with
    | Some tok -> R.Option (Some (
        (* "indirect" *) token env tok
      ))
    | None -> R.Option None)
  in
  let v3 = (* "case" *) token env v3 in
  let v4 = map_bound_identifier env v4 in
  let v5 =
    (match v5 with
    | Some x -> R.Option (Some (
        map_enum_entry_suffix env x
      ))
    | None -> R.Option None)
  in
  let v6 =
    R.List (List.map (fun (v1, v2, v3) ->
      let v1 = (* "," *) token env v1 in
      let v2 = map_bound_identifier env v2 in
      let v3 =
        (match v3 with
        | Some x -> R.Option (Some (
            map_enum_entry_suffix env x
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2; v3]
    ) v6)
  in
  let v7 =
    (match v7 with
    | Some tok -> R.Option (Some (
        (* ";" *) token env tok
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3; v4; v5; v6; v7]

and map_enum_entry_suffix (env : env) (x : CST.enum_entry_suffix) =
  (match x with
  | `Enum_type_params (v1, v2, v3) -> R.Case ("Enum_type_params",
      let v1 = (* "(" *) token env v1 in
      let v2 =
        (match v2 with
        | Some (v1, v2, v3, v4) -> R.Option (Some (
            let v1 =
              (match v1 with
              | Some x -> R.Option (Some (
                  map_tuple_type_item_identifier env x
                ))
              | None -> R.Option None)
            in
            let v2 = map_type_ env v2 in
            let v3 =
              (match v3 with
              | Some x -> R.Option (Some (
                  map_expression_without_willset_didset env x
                ))
              | None -> R.Option None)
            in
            let v4 =
              R.List (List.map (fun (v1, v2, v3, v4) ->
                let v1 = (* "," *) token env v1 in
                let v2 =
                  (match v2 with
                  | Some x -> R.Option (Some (
                      map_tuple_type_item_identifier env x
                    ))
                  | None -> R.Option None)
                in
                let v3 = map_type_ env v3 in
                let v4 =
                  (match v4 with
                  | Some x -> R.Option (Some (
                      map_expression_without_willset_didset env x
                    ))
                  | None -> R.Option None)
                in
                R.Tuple [v1; v2; v3; v4]
              ) v4)
            in
            R.Tuple [v1; v2; v3; v4]
          ))
        | None -> R.Option None)
      in
      let v3 = (* ")" *) token env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Equal_sign_exp x -> R.Case ("Equal_sign_exp",
      map_expression_without_willset_didset env x
    )
  )

and map_existential_type (env : env) ((v1, v2) : CST.existential_type) =
  let v1 = (* "any" *) token env v1 in
  let v2 = map_unannotated_type env v2 in
  R.Tuple [v1; v2]

and map_expr_hack_at_ternary_binary_call_suffix (env : env) (x : CST.expr_hack_at_ternary_binary_call_suffix) =
  map_value_arguments env x

and map_expr_hack_at_ternary_binary_suffix (env : env) (x : CST.expr_hack_at_ternary_binary_suffix) =
  (match x with
  | `Exp x -> R.Case ("Exp",
      map_directly_assignable_expression env x
    )
  | `Expr_hack_at_tern_bin_call (v1, v2) -> R.Case ("Expr_hack_at_tern_bin_call",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 =
        map_expr_hack_at_ternary_binary_call_suffix env v2
      in
      R.Tuple [v1; v2]
    )
  )

and map_expression (env : env) (x : CST.expression) =
  (match x with
  | `Choice_simple_id x -> R.Case ("Choice_simple_id",
      (match x with
      | `Simple_id x -> R.Case ("Simple_id",
          map_bound_identifier env x
        )
      | `Un_exp x -> R.Case ("Un_exp",
          map_unary_expression env x
        )
      | `Bin_exp x -> R.Case ("Bin_exp",
          map_binary_expression env x
        )
      | `Tern_exp x -> R.Case ("Tern_exp",
          map_ternary_expression env x
        )
      | `Prim_exp x -> R.Case ("Prim_exp",
          map_primary_expression env x
        )
      | `If_stmt x -> R.Case ("If_stmt",
          map_if_statement env x
        )
      | `Switch_stmt x -> R.Case ("Switch_stmt",
          map_switch_statement env x
        )
      | `Assign x -> R.Case ("Assign",
          map_assignment env x
        )
      | `Value_param_pack x -> R.Case ("Value_param_pack",
          map_value_parameter_pack env x
        )
      | `Value_pack_expa x -> R.Case ("Value_pack_expa",
          map_value_pack_expansion env x
        )
      | `Exp_imme_quest (v1, v2) -> R.Case ("Exp_imme_quest",
          let v1 = map_directly_assignable_expression env v1 in
          let v2 = (* "?" *) token env v2 in
          R.Tuple [v1; v2]
        )
      )
    )
  | `Semg_exp_ellips tok -> R.Case ("Semg_exp_ellips",
      (* "..." *) token env tok
    )
  | `Semg_ellips_meta tok -> R.Case ("Semg_ellips_meta",
      (* pattern \$\.\.\.[a-zA-Z_][a-zA-Z_0-9]* *) token env tok
    )
  | `Semg_deep_ellips (v1, v2, v3) -> R.Case ("Semg_deep_ellips",
      let v1 = (* "<..." *) token env v1 in
      let v2 = map_directly_assignable_expression env v2 in
      let v3 = map_custom_operator env v3 in
      R.Tuple [v1; v2; v3]
    )
  )

and map_expression_with_willset_didset (env : env) ((v1, v2, v3) : CST.expression_with_willset_didset) =
  let v1 = (* eq_custom *) token env v1 in
  let v2 = map_directly_assignable_expression env v2 in
  let v3 = map_willset_didset_block env v3 in
  R.Tuple [v1; v2; v3]

and map_expression_without_willset_didset (env : env) ((v1, v2) : CST.expression_without_willset_didset) =
  let v1 = (* eq_custom *) token env v1 in
  let v2 = map_directly_assignable_expression env v2 in
  R.Tuple [v1; v2]

and map_fn_call_lambda_arguments (env : env) ((v1, v2) : CST.fn_call_lambda_arguments) =
  let v1 = map_lambda_literal env v1 in
  let v2 =
    R.List (List.map (fun (v1, v2, v3) ->
      let v1 = map_bound_identifier env v1 in
      let v2 = (* ":" *) token env v2 in
      let v3 = map_lambda_literal env v3 in
      R.Tuple [v1; v2; v3]
    ) v2)
  in
  R.Tuple [v1; v2]

and map_for_statement (env : env) ((v1, v2, v3, v4, v5, v6, v7, v8, v9, v10) : CST.for_statement) =
  let v1 = (* "for" *) token env v1 in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_try_operator env x
      ))
    | None -> R.Option None)
  in
  let v3 =
    (match v3 with
    | Some tok -> R.Option (Some (
        (* "await" *) token env tok
      ))
    | None -> R.Option None)
  in
  let v4 =
    (match v4 with
    | Some tok -> R.Option (Some (
        (* "unsafe" *) token env tok
      ))
    | None -> R.Option None)
  in
  let v5 = map_binding_pattern_no_expr env v5 in
  let v6 =
    (match v6 with
    | Some x -> R.Option (Some (
        map_type_annotation env x
      ))
    | None -> R.Option None)
  in
  let v7 = (* "in" *) token env v7 in
  let v8 = map_for_statement_collection env v8 in
  let v9 =
    (match v9 with
    | Some x -> R.Option (Some (
        map_where_clause env x
      ))
    | None -> R.Option None)
  in
  let v10 = map_function_body env v10 in
  R.Tuple [v1; v2; v3; v4; v5; v6; v7; v8; v9; v10]

and map_for_statement_collection (env : env) (x : CST.for_statement_collection) =
  (match x with
  | `Exp x -> R.Case ("Exp",
      map_directly_assignable_expression env x
    )
  | `For_stmt_await (v1, v2) -> R.Case ("For_stmt_await",
      let v1 = (* "await" *) token env v1 in
      let v2 = map_directly_assignable_expression env v2 in
      R.Tuple [v1; v2]
    )
  | `For_stmt_unsafe (v1, v2) -> R.Case ("For_stmt_unsafe",
      let v1 = (* "unsafe" *) token env v1 in
      let v2 = map_directly_assignable_expression env v2 in
      R.Tuple [v1; v2]
    )
  )

and map_function_body (env : env) (x : CST.function_body) =
  map_block env x

and map_function_declaration (env : env) ((v1, v2) : CST.function_declaration) =
  let v1 = map_bodyless_function_declaration env v1 in
  let v2 = map_function_body env v2 in
  R.Tuple [v1; v2]

and map_function_type (env : env) ((v1, v2, v3, v4, v5) : CST.function_type) =
  let v1 =
    (match v1 with
    | `Tuple_type x -> R.Case ("Tuple_type",
        map_tuple_type env x
      )
    | `Unan_type x -> R.Case ("Unan_type",
        map_unannotated_type env x
      )
    )
  in
  let v2 =
    (match v2 with
    | Some tok -> R.Option (Some (
        (* async_keyword_custom *) token env tok
      ))
    | None -> R.Option None)
  in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_anon_choice_throws_clause_02977fc env x
      ))
    | None -> R.Option None)
  in
  let v4 = (* arrow_operator_custom *) token env v4 in
  let v5 = map_type_ env v5 in
  R.Tuple [v1; v2; v3; v4; v5]

and map_function_value_parameter (env : env) ((v1, v2, v3) : CST.function_value_parameter) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_attribute env x
      ))
    | None -> R.Option None)
  in
  let v2 = map_parameter env v2 in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_expression_without_willset_didset env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3]

and map_function_value_parameters (env : env) (xs : CST.function_value_parameters) =
  R.List (List.map (fun (v1, v2, v3) ->
    let v1 = (* "(" *) token env v1 in
    let v2 =
      (match v2 with
      | Some (v1, v2, v3) -> R.Option (Some (
          let v1 = map_function_value_parameter env v1 in
          let v2 =
            R.List (List.map (fun (v1, v2) ->
              let v1 = (* "," *) token env v1 in
              let v2 = map_function_value_parameter env v2 in
              R.Tuple [v1; v2]
            ) v2)
          in
          let v3 =
            (match v3 with
            | Some tok -> R.Option (Some (
                (* "," *) token env tok
              ))
            | None -> R.Option None)
          in
          R.Tuple [v1; v2; v3]
        ))
      | None -> R.Option None)
    in
    let v3 = (* ")" *) token env v3 in
    R.Tuple [v1; v2; v3]
  ) xs)

and map_getter_effects (env : env) (xs : CST.getter_effects) =
  R.List (List.map (fun x ->
    (match x with
    | `Async_kw tok -> R.Case ("Async_kw",
        (* async_keyword_custom *) token env tok
      )
    | `Throws_clause x -> R.Case ("Throws_clause",
        map_throws_clause env x
      )
    | `Throws x -> R.Case ("Throws",
        map_throws env x
      )
    )
  ) xs)

and map_getter_specifier (env : env) ((v1, v2, v3) : CST.getter_specifier) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_mutation_modifier env x
      ))
    | None -> R.Option None)
  in
  let v2 = (* "get" *) token env v2 in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_getter_effects env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3]

and map_guard_statement (env : env) ((v1, v2, v3, v4, v5) : CST.guard_statement) =
  let v1 = (* "guard" *) token env v1 in
  let v2 = map_if_condition_sequence_item env v2 in
  let v3 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "," *) token env v1 in
      let v2 = map_if_condition_sequence_item env v2 in
      R.Tuple [v1; v2]
    ) v3)
  in
  let v4 = (* else *) token env v4 in
  let v5 = map_function_body env v5 in
  R.Tuple [v1; v2; v3; v4; v5]

and map_if_condition_sequence_item (env : env) (x : CST.if_condition_sequence_item) =
  (match x with
  | `If_let_bind (v1, v2, v3) -> R.Case ("If_let_bind",
      let v1 = map_direct_or_indirect_binding env v1 in
      let v2 =
        (match v2 with
        | Some x -> R.Option (Some (
            map_expression_without_willset_didset env x
          ))
        | None -> R.Option None)
      in
      let v3 =
        (match v3 with
        | Some x -> R.Option (Some (
            map_where_clause env x
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2; v3]
    )
  | `Exp x -> R.Case ("Exp",
      map_directly_assignable_expression env x
    )
  | `Avai_cond (v1, v2, v3, v4, v5, v6, v7) -> R.Case ("Avai_cond",
      let v1 = (* hash_symbol_custom *) token env v1 in
      let v2 =
        (match v2 with
        | `Avai tok -> R.Case ("Avai",
            (* "available" *) token env tok
          )
        | `Unav tok -> R.Case ("Unav",
            (* "unavailable" *) token env tok
          )
        )
      in
      let v3 = (* "(" *) token env v3 in
      let v4 = map_availability_argument env v4 in
      let v5 =
        R.List (List.map (fun (v1, v2) ->
          let v1 = (* "," *) token env v1 in
          let v2 = map_availability_argument env v2 in
          R.Tuple [v1; v2]
        ) v5)
      in
      let v6 =
        (match v6 with
        | Some tok -> R.Option (Some (
            (* "," *) token env tok
          ))
        | None -> R.Option None)
      in
      let v7 = (* ")" *) token env v7 in
      R.Tuple [v1; v2; v3; v4; v5; v6; v7]
    )
  )

and map_if_statement (env : env) ((v1, v2, v3, v4, v5) : CST.if_statement) =
  let v1 = (* "if" *) token env v1 in
  let v2 = map_if_condition_sequence_item env v2 in
  let v3 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "," *) token env v1 in
      let v2 = map_if_condition_sequence_item env v2 in
      R.Tuple [v1; v2]
    ) v3)
  in
  let v4 = map_function_body env v4 in
  let v5 =
    (match v5 with
    | Some (v1, v2) -> R.Option (Some (
        let v1 = (* else *) token env v1 in
        let v2 = map_else_options env v2 in
        R.Tuple [v1; v2]
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3; v4; v5]

and map_import_declaration (env : env) ((v1, v2, v3, v4) : CST.import_declaration) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = (* "import" *) token env v2 in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_import_kind env x
      ))
    | None -> R.Option None)
  in
  let v4 = map_identifier env v4 in
  R.Tuple [v1; v2; v3; v4]

and map_inheritance_specifier (env : env) (x : CST.inheritance_specifier) =
  (match x with
  | `User_type x -> R.Case ("User_type",
      map_user_type env x
    )
  | `Func_type x -> R.Case ("Func_type",
      map_function_type env x
    )
  | `Supp_cons x -> R.Case ("Supp_cons",
      map_suppressed_constraint env x
    )
  )

and map_inheritance_specifiers (env : env) ((v1, v2) : CST.inheritance_specifiers) =
  let v1 = map_annotated_inheritance_specifier env v1 in
  let v2 =
    R.List (List.map (fun (v1, v2) ->
      let v1 =
        (match v1 with
        | `COMMA tok -> R.Case ("COMMA",
            (* "," *) token env tok
          )
        | `AMP tok -> R.Case ("AMP",
            (* "&" *) token env tok
          )
        )
      in
      let v2 = map_annotated_inheritance_specifier env v2 in
      R.Tuple [v1; v2]
    ) v2)
  in
  R.Tuple [v1; v2]

and map_init_declaration (env : env) ((v1, v2, v3, v4, v5, v6, v7, v8, v9, v10) : CST.init_declaration) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 =
    (match v2 with
    | Some tok -> R.Option (Some (
        (* "class" *) token env tok
      ))
    | None -> R.Option None)
  in
  let v3 = (* "init" *) token env v3 in
  let v4 =
    (match v4 with
    | Some x -> R.Option (Some (
        (match x with
        | `Quest tok -> R.Case ("Quest",
            (* "?" *) token env tok
          )
        | `Bang x -> R.Case ("Bang",
            map_bang env x
          )
        )
      ))
    | None -> R.Option None)
  in
  let v5 =
    (match v5 with
    | Some x -> R.Option (Some (
        map_type_parameters env x
      ))
    | None -> R.Option None)
  in
  let v6 = map_function_value_parameters env v6 in
  let v7 =
    (match v7 with
    | Some tok -> R.Option (Some (
        (* async_keyword_custom *) token env tok
      ))
    | None -> R.Option None)
  in
  let v8 =
    (match v8 with
    | Some x -> R.Option (Some (
        map_anon_choice_throws_clause_02977fc env x
      ))
    | None -> R.Option None)
  in
  let v9 =
    (match v9 with
    | Some x -> R.Option (Some (
        map_type_constraints env x
      ))
    | None -> R.Option None)
  in
  let v10 =
    (match v10 with
    | Some x -> R.Option (Some (
        map_function_body env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3; v4; v5; v6; v7; v8; v9; v10]

and map_interpolation (env : env) ((v1, v2, v3) : CST.interpolation) =
  let v1 = (* "\\(" *) token env v1 in
  let v2 = map_interpolation_contents env v2 in
  let v3 = (* ")" *) token env v3 in
  R.Tuple [v1; v2; v3]

and map_interpolation_contents (env : env) ((v1, v2, v3) : CST.interpolation_contents) =
  let v1 = map_value_argument env v1 in
  let v2 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "," *) token env v1 in
      let v2 = map_value_argument env v2 in
      R.Tuple [v1; v2]
    ) v2)
  in
  let v3 =
    (match v3 with
    | Some tok -> R.Option (Some (
        (* "," *) token env tok
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3]

and map_key_path_component (env : env) (x : CST.key_path_component) =
  (match x with
  | `Simple_id_rep_key_path_postfs (v1, v2) -> R.Case ("Simple_id_rep_key_path_postfs",
      let v1 = map_bound_identifier env v1 in
      let v2 =
        R.List (List.map (map_key_path_postfixes env) v2)
      in
      R.Tuple [v1; v2]
    )
  | `Rep1_key_path_postfs xs -> R.Case ("Rep1_key_path_postfs",
      R.List (List.map (map_key_path_postfixes env) xs)
    )
  )

and map_key_path_postfixes (env : env) (x : CST.key_path_postfixes) =
  (match x with
  | `QMARK tok -> R.Case ("QMARK",
      (* "?" *) token env tok
    )
  | `Bang x -> R.Case ("Bang",
      map_bang env x
    )
  | `Self tok -> R.Case ("Self",
      (* "self" *) token env tok
    )
  | `LBRACK_opt_value_arg_rep_COMMA_value_arg_RBRACK (v1, v2, v3) -> R.Case ("LBRACK_opt_value_arg_rep_COMMA_value_arg_RBRACK",
      let v1 = (* "[" *) token env v1 in
      let v2 =
        (match v2 with
        | Some (v1, v2) -> R.Option (Some (
            let v1 = map_value_argument env v1 in
            let v2 =
              R.List (List.map (fun (v1, v2) ->
                let v1 = (* "," *) token env v1 in
                let v2 = map_value_argument env v2 in
                R.Tuple [v1; v2]
              ) v2)
            in
            R.Tuple [v1; v2]
          ))
        | None -> R.Option None)
      in
      let v3 = (* "]" *) token env v3 in
      R.Tuple [v1; v2; v3]
    )
  )

and map_labeled_statement (env : env) ((v1, v2) : CST.labeled_statement) =
  let v1 =
    (match v1 with
    | Some tok -> R.Option (Some (
        (* statement_label *) token env tok
      ))
    | None -> R.Option None)
  in
  let v2 =
    (match v2 with
    | `For_stmt x -> R.Case ("For_stmt",
        map_for_statement env x
      )
    | `While_stmt x -> R.Case ("While_stmt",
        map_while_statement env x
      )
    | `Repeat_while_stmt x -> R.Case ("Repeat_while_stmt",
        map_repeat_while_statement env x
      )
    | `Do_stmt x -> R.Case ("Do_stmt",
        map_do_statement env x
      )
    | `If_stmt x -> R.Case ("If_stmt",
        map_if_statement env x
      )
    | `Guard_stmt x -> R.Case ("Guard_stmt",
        map_guard_statement env x
      )
    | `Switch_stmt x -> R.Case ("Switch_stmt",
        map_switch_statement env x
      )
    )
  in
  R.Tuple [v1; v2]

and map_lambda_function_type (env : env) ((v1, v2, v3, v4) : CST.lambda_function_type) =
  let v1 =
    (match v1 with
    | `Lambda_func_type_params x -> R.Case ("Lambda_func_type_params",
        map_lambda_function_type_parameters env x
      )
    | `LPAR_opt_lambda_func_type_params_RPAR (v1, v2, v3) -> R.Case ("LPAR_opt_lambda_func_type_params_RPAR",
        let v1 = (* "(" *) token env v1 in
        let v2 =
          (match v2 with
          | Some x -> R.Option (Some (
              map_lambda_function_type_parameters env x
            ))
          | None -> R.Option None)
        in
        let v3 = (* ")" *) token env v3 in
        R.Tuple [v1; v2; v3]
      )
    )
  in
  let v2 =
    (match v2 with
    | Some tok -> R.Option (Some (
        (* async_keyword_custom *) token env tok
      ))
    | None -> R.Option None)
  in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_anon_choice_throws_clause_02977fc env x
      ))
    | None -> R.Option None)
  in
  let v4 =
    map_anon_opt_arrow_op_opt_param_modifs_poss_impl_unwr_type_5f1bf49 env v4
  in
  R.Tuple [v1; v2; v3; v4]

and map_lambda_function_type_parameters (env : env) ((v1, v2, v3) : CST.lambda_function_type_parameters) =
  let v1 = map_lambda_parameter env v1 in
  let v2 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "," *) token env v1 in
      let v2 = map_lambda_parameter env v2 in
      R.Tuple [v1; v2]
    ) v2)
  in
  let v3 =
    (match v3 with
    | Some tok -> R.Option (Some (
        (* "," *) token env tok
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3]

and map_lambda_literal (env : env) ((v1, v2, v3, v4) : CST.lambda_literal) =
  let v1 =
    (match v1 with
    | `LCURL tok -> R.Case ("LCURL",
        (* "{" *) token env tok
      )
    | `HATLCURL tok -> R.Case ("HATLCURL",
        (* "^{" *) token env tok
      )
    )
  in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_lambda_type_declaration env x
      ))
    | None -> R.Option None)
  in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_statements env x
      ))
    | None -> R.Option None)
  in
  let v4 = (* "}" *) token env v4 in
  R.Tuple [v1; v2; v3; v4]

and map_lambda_parameter (env : env) (v1 : CST.lambda_parameter) =
  (match v1 with
  | `Self_exp tok -> R.Case ("Self_exp",
      (* "self" *) token env tok
    )
  | `Simple_id x -> R.Case ("Simple_id",
      map_bound_identifier env x
    )
  | `Opt_simple_id_simple_id_COLON_opt_param_modifs_poss_impl_unwr_type (v1, v2, v3, v4, v5) -> R.Case ("Opt_simple_id_simple_id_COLON_opt_param_modifs_poss_impl_unwr_type",
      let v1 =
        (match v1 with
        | Some x -> R.Option (Some (
            map_bound_identifier env x
          ))
        | None -> R.Option None)
      in
      let v2 = map_bound_identifier env v2 in
      let v3 = (* ":" *) token env v3 in
      let v4 =
        (match v4 with
        | Some x -> R.Option (Some (
            map_parameter_modifiers env x
          ))
        | None -> R.Option None)
      in
      let v5 = map_possibly_implicitly_unwrapped_type env v5 in
      R.Tuple [v1; v2; v3; v4; v5]
    )
  )

and map_lambda_type_declaration (env : env) ((v1, v2, v3, v4) : CST.lambda_type_declaration) =
  let v1 = R.List (List.map (map_attribute env) v1) in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_capture_list env x
      ))
    | None -> R.Option None)
  in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_lambda_function_type env x
      ))
    | None -> R.Option None)
  in
  let v4 = (* "in" *) token env v4 in
  R.Tuple [v1; v2; v3; v4]

and map_local_declaration (env : env) (x : CST.local_declaration) =
  (match x with
  | `Local_prop_decl (v1, v2) -> R.Case ("Local_prop_decl",
      let v1 =
        (match v1 with
        | Some x -> R.Option (Some (
            map_locally_permitted_modifiers env x
          ))
        | None -> R.Option None)
      in
      let v2 = map_modifierless_property_declaration env v2 in
      R.Tuple [v1; v2]
    )
  | `Local_typeas_decl (v1, v2) -> R.Case ("Local_typeas_decl",
      let v1 =
        (match v1 with
        | Some x -> R.Option (Some (
            map_locally_permitted_modifiers env x
          ))
        | None -> R.Option None)
      in
      let v2 = map_modifierless_typealias_declaration env v2 in
      R.Tuple [v1; v2]
    )
  | `Local_func_decl (v1, v2) -> R.Case ("Local_func_decl",
      let v1 =
        (match v1 with
        | Some x -> R.Option (Some (
            map_locally_permitted_modifiers env x
          ))
        | None -> R.Option None)
      in
      let v2 = map_modifierless_function_declaration env v2 in
      R.Tuple [v1; v2]
    )
  | `Local_class_decl (v1, v2) -> R.Case ("Local_class_decl",
      let v1 =
        (match v1 with
        | Some x -> R.Option (Some (
            map_locally_permitted_modifiers env x
          ))
        | None -> R.Option None)
      in
      let v2 = map_modifierless_class_declaration env v2 in
      R.Tuple [v1; v2]
    )
  )

and map_local_statement (env : env) (x : CST.local_statement) =
  (match x with
  | `Choice_exp x -> R.Case ("Choice_exp",
      (match x with
      | `Exp x -> R.Case ("Exp",
          map_directly_assignable_expression env x
        )
      | `Local_decl x -> R.Case ("Local_decl",
          map_local_declaration env x
        )
      | `Labe_stmt x -> R.Case ("Labe_stmt",
          map_labeled_statement env x
        )
      | `Cont_tran_stmt x -> R.Case ("Cont_tran_stmt",
          map_control_transfer_statement env x
        )
      )
    )
  | `Dire x -> R.Case ("Dire",
      map_directive env x
    )
  | `Diag x -> R.Case ("Diag",
      map_diagnostic env x
    )
  )

and map_locally_permitted_modifiers (env : env) (xs : CST.locally_permitted_modifiers) =
  R.List (List.map (fun x ->
    (match x with
    | `Choice_attr x -> R.Case ("Choice_attr",
        (match x with
        | `Attr x -> R.Case ("Attr",
            map_attribute env x
          )
        | `Loca_perm_modi x -> R.Case ("Loca_perm_modi",
            map_locally_permitted_modifier env x
          )
        )
      )
    | `Attr_rep1_dire (v1, v2) -> R.Case ("Attr_rep1_dire",
        let v1 = map_attribute env v1 in
        let v2 = R.List (List.map (map_directive env) v2) in
        R.Tuple [v1; v2]
      )
    )
  ) xs)

and map_metatype (env : env) ((v1, v2, v3) : CST.metatype) =
  let v1 = map_unannotated_type env v1 in
  let v2 = (* "." *) token env v2 in
  let v3 =
    (match v3 with
    | `Type tok -> R.Case ("Type",
        (* "Type" *) token env tok
      )
    | `Prot tok -> R.Case ("Prot",
        (* "Protocol" *) token env tok
      )
    )
  in
  R.Tuple [v1; v2; v3]

and map_modifierless_class_declaration (env : env) (x : CST.modifierless_class_declaration) =
  (match x with
  | `Choice_class_simple_id_opt_type_params_opt_COLON_inhe_specis_opt_type_consts_class_body (v1, v2, v3, v4, v5, v6) -> R.Case ("Choice_class_simple_id_opt_type_params_opt_COLON_inhe_specis_opt_type_consts_class_body",
      let v1 =
        (match v1 with
        | `Class tok -> R.Case ("Class",
            (* "class" *) token env tok
          )
        | `Struct tok -> R.Case ("Struct",
            (* "struct" *) token env tok
          )
        | `Actor tok -> R.Case ("Actor",
            (* "actor" *) token env tok
          )
        )
      in
      let v2 = map_bound_identifier env v2 in
      let v3 =
        (match v3 with
        | Some x -> R.Option (Some (
            map_type_parameters env x
          ))
        | None -> R.Option None)
      in
      let v4 =
        (match v4 with
        | Some (v1, v2) -> R.Option (Some (
            let v1 = (* ":" *) token env v1 in
            let v2 = map_inheritance_specifiers env v2 in
            R.Tuple [v1; v2]
          ))
        | None -> R.Option None)
      in
      let v5 =
        (match v5 with
        | Some x -> R.Option (Some (
            map_type_constraints env x
          ))
        | None -> R.Option None)
      in
      let v6 = map_class_body env v6 in
      R.Tuple [v1; v2; v3; v4; v5; v6]
    )
  | `Exte_unan_type_opt_type_params_opt_COLON_inhe_specis_opt_type_consts_class_body (v1, v2, v3, v4, v5, v6) -> R.Case ("Exte_unan_type_opt_type_params_opt_COLON_inhe_specis_opt_type_consts_class_body",
      let v1 = (* "extension" *) token env v1 in
      let v2 = map_unannotated_type env v2 in
      let v3 =
        (match v3 with
        | Some x -> R.Option (Some (
            map_type_parameters env x
          ))
        | None -> R.Option None)
      in
      let v4 =
        (match v4 with
        | Some (v1, v2) -> R.Option (Some (
            let v1 = (* ":" *) token env v1 in
            let v2 = map_inheritance_specifiers env v2 in
            R.Tuple [v1; v2]
          ))
        | None -> R.Option None)
      in
      let v5 =
        (match v5 with
        | Some x -> R.Option (Some (
            map_type_constraints env x
          ))
        | None -> R.Option None)
      in
      let v6 = map_class_body env v6 in
      R.Tuple [v1; v2; v3; v4; v5; v6]
    )
  | `Opt_indi_enum_simple_id_opt_type_params_opt_COLON_inhe_specis_opt_type_consts_enum_class_body (v1, v2, v3, v4, v5, v6, v7) -> R.Case ("Opt_indi_enum_simple_id_opt_type_params_opt_COLON_inhe_specis_opt_type_consts_enum_class_body",
      let v1 =
        (match v1 with
        | Some tok -> R.Option (Some (
            (* "indirect" *) token env tok
          ))
        | None -> R.Option None)
      in
      let v2 = (* "enum" *) token env v2 in
      let v3 = map_bound_identifier env v3 in
      let v4 =
        (match v4 with
        | Some x -> R.Option (Some (
            map_type_parameters env x
          ))
        | None -> R.Option None)
      in
      let v5 =
        (match v5 with
        | Some (v1, v2) -> R.Option (Some (
            let v1 = (* ":" *) token env v1 in
            let v2 = map_inheritance_specifiers env v2 in
            R.Tuple [v1; v2]
          ))
        | None -> R.Option None)
      in
      let v6 =
        (match v6 with
        | Some x -> R.Option (Some (
            map_type_constraints env x
          ))
        | None -> R.Option None)
      in
      let v7 = map_enum_class_body env v7 in
      R.Tuple [v1; v2; v3; v4; v5; v6; v7]
    )
  )

and map_modifierless_function_declaration (env : env) ((v1, v2) : CST.modifierless_function_declaration) =
  let v1 =
    map_modifierless_function_declaration_no_body env v1
  in
  let v2 = map_function_body env v2 in
  R.Tuple [v1; v2]

and map_modifierless_function_declaration_no_body (env : env) ((v1, v2, v3, v4, v5, v6, v7) : CST.modifierless_function_declaration_no_body) =
  let v1 = map_non_constructor_function_decl env v1 in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_type_parameters env x
      ))
    | None -> R.Option None)
  in
  let v3 = map_function_value_parameters env v3 in
  let v4 =
    (match v4 with
    | Some tok -> R.Option (Some (
        (* async_keyword_custom *) token env tok
      ))
    | None -> R.Option None)
  in
  let v5 =
    (match v5 with
    | Some x -> R.Option (Some (
        map_anon_choice_throws_clause_02977fc env x
      ))
    | None -> R.Option None)
  in
  let v6 =
    map_anon_opt_arrow_op_opt_param_modifs_poss_impl_unwr_type_5f1bf49 env v6
  in
  let v7 =
    (match v7 with
    | Some x -> R.Option (Some (
        map_type_constraints env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3; v4; v5; v6; v7]

and map_modifierless_property_declaration (env : env) ((v1, v2, v3) : CST.modifierless_property_declaration) =
  let v1 = map_possibly_async_binding_pattern_kind env v1 in
  let v2 =
    map_single_modifierless_property_declaration env v2
  in
  let v3 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "," *) token env v1 in
      let v2 =
        map_single_modifierless_property_declaration env v2
      in
      R.Tuple [v1; v2]
    ) v3)
  in
  R.Tuple [v1; v2; v3]

and map_modifierless_typealias_declaration (env : env) ((v1, v2, v3, v4, v5) : CST.modifierless_typealias_declaration) =
  let v1 = (* "typealias" *) token env v1 in
  let v2 = map_bound_identifier env v2 in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_type_parameters env x
      ))
    | None -> R.Option None)
  in
  let v4 = (* eq_custom *) token env v4 in
  let v5 = map_type_ env v5 in
  R.Tuple [v1; v2; v3; v4; v5]

and map_modifiers (env : env) (xs : CST.modifiers) =
  R.List (List.map (fun x ->
    (match x with
    | `Non_local_scope_modi x -> R.Case ("Non_local_scope_modi",
        map_non_local_scope_modifier env x
      )
    | `Rep1_choice_choice_attr x -> R.Case ("Rep1_choice_choice_attr",
        map_locally_permitted_modifiers env x
      )
    )
  ) xs)

and map_navigable_type_expression (env : env) (x : CST.navigable_type_expression) =
  (match x with
  | `User_type x -> R.Case ("User_type",
      map_user_type env x
    )
  | `Array_type x -> R.Case ("Array_type",
      map_array_type env x
    )
  | `Dict_type x -> R.Case ("Dict_type",
      map_dictionary_type env x
    )
  )

and map_no_expr_pattern_already_bound (env : env) ((v1, v2) : CST.no_expr_pattern_already_bound) =
  let v1 =
    (match v1 with
    | `Univ_allo_pat x -> R.Case ("Univ_allo_pat",
        map_universally_allowed_pattern env x
      )
    | `Bound_id x -> R.Case ("Bound_id",
        map_bound_identifier env x
      )
    )
  in
  let v2 =
    (match v2 with
    | Some tok -> R.Option (Some (
        (* "?" *) token env tok
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2]

and map_opaque_type (env : env) ((v1, v2) : CST.opaque_type) =
  let v1 = (* "some" *) token env v1 in
  let v2 = map_unannotated_type env v2 in
  R.Tuple [v1; v2]

and map_operator_declaration (env : env) ((v1, v2, v3, v4, v5) : CST.operator_declaration) =
  let v1 =
    (match v1 with
    | `Prefix tok -> R.Case ("Prefix",
        (* "prefix" *) token env tok
      )
    | `Infix tok -> R.Case ("Infix",
        (* "infix" *) token env tok
      )
    | `Post tok -> R.Case ("Post",
        (* "postfix" *) token env tok
      )
    )
  in
  let v2 = (* "operator" *) token env v2 in
  let v3 = map_referenceable_operator env v3 in
  let v4 =
    (match v4 with
    | Some (v1, v2) -> R.Option (Some (
        let v1 = (* ":" *) token env v1 in
        let v2 = map_bound_identifier env v2 in
        R.Tuple [v1; v2]
      ))
    | None -> R.Option None)
  in
  let v5 =
    (match v5 with
    | Some x -> R.Option (Some (
        map_deprecated_operator_declaration_body env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3; v4; v5]

and map_optional_type (env : env) ((v1, v2) : CST.optional_type) =
  let v1 =
    (match v1 with
    | `User_type x -> R.Case ("User_type",
        map_user_type env x
      )
    | `Tuple_type x -> R.Case ("Tuple_type",
        map_tuple_type env x
      )
    | `Array_type x -> R.Case ("Array_type",
        map_array_type env x
      )
    | `Dict_type x -> R.Case ("Dict_type",
        map_dictionary_type env x
      )
    | `Brac_qual_type x -> R.Case ("Brac_qual_type",
        map_bracket_qualified_type env x
      )
    )
  in
  let v2 =
    R.List (List.map (fun x ->
      (match x with
      | `Imme_quest tok -> R.Case ("Imme_quest",
          (* "?" *) token env tok
        )
      | `Double_opt tok -> R.Case ("Double_opt",
          (* double_optional_custom *) token env tok
        )
      )
    ) v2)
  in
  R.Tuple [v1; v2]

and map_parameter (env : env) (x : CST.parameter) =
  (match x with
  | `Opt_simple_id_simple_id_COLON_opt_param_modifs_poss_impl_unwr_type_opt_three_dot_op (v1, v2, v3, v4, v5, v6) -> R.Case ("Opt_simple_id_simple_id_COLON_opt_param_modifs_poss_impl_unwr_type_opt_three_dot_op",
      let v1 =
        (match v1 with
        | Some x -> R.Option (Some (
            map_bound_identifier env x
          ))
        | None -> R.Option None)
      in
      let v2 = map_bound_identifier env v2 in
      let v3 = (* ":" *) token env v3 in
      let v4 =
        (match v4 with
        | Some x -> R.Option (Some (
            map_parameter_modifiers env x
          ))
        | None -> R.Option None)
      in
      let v5 = map_possibly_implicitly_unwrapped_type env v5 in
      let v6 =
        (match v6 with
        | Some tok -> R.Option (Some (
            (* "..." *) token env tok
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2; v3; v4; v5; v6]
    )
  | `Semg_ellips tok -> R.Case ("Semg_ellips",
      (* "..." *) token env tok
    )
  | `Semg_ellips_meta tok -> R.Case ("Semg_ellips_meta",
      (* pattern \$\.\.\.[a-zA-Z_][a-zA-Z_0-9]* *) token env tok
    )
  )

and map_parenthesized_type (env : env) ((v1, v2, v3) : CST.parenthesized_type) =
  let v1 = (* "(" *) token env v1 in
  let v2 =
    (match v2 with
    | `Opaque_type x -> R.Case ("Opaque_type",
        map_opaque_type env x
      )
    | `Exis_type x -> R.Case ("Exis_type",
        map_existential_type env x
      )
    | `Dict_type x -> R.Case ("Dict_type",
        map_dictionary_type env x
      )
    )
  in
  let v3 = (* ")" *) token env v3 in
  R.Tuple [v1; v2; v3]

and map_possibly_implicitly_unwrapped_type (env : env) ((v1, v2) : CST.possibly_implicitly_unwrapped_type) =
  let v1 = map_type_ env v1 in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_imm_tok_bang env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2]

and map_postfix_ifconfig_block (env : env) ((v1, v2, v3, v4, v5, v6) : CST.postfix_ifconfig_block) =
  let v1 = (* postfix_directive_if *) token env v1 in
  let v2 = map_compilation_condition env v2 in
  let v3 =
    R.List (List.map (map_postfix_ifconfig_entry env) v3)
  in
  let v4 =
    R.List (List.map (fun (v1, v2, v3) ->
      let v1 = (* directive_elseif *) token env v1 in
      let v2 = map_compilation_condition env v2 in
      let v3 =
        R.List (List.map (map_postfix_ifconfig_entry env) v3)
      in
      R.Tuple [v1; v2; v3]
    ) v4)
  in
  let v5 =
    (match v5 with
    | Some (v1, v2) -> R.Option (Some (
        let v1 = (* directive_else *) token env v1 in
        let v2 =
          R.List (List.map (map_postfix_ifconfig_entry env) v2)
        in
        R.Tuple [v1; v2]
      ))
    | None -> R.Option None)
  in
  let v6 = (* directive_endif *) token env v6 in
  R.Tuple [v1; v2; v3; v4; v5; v6]

and map_postfix_ifconfig_entry (env : env) (x : CST.postfix_ifconfig_entry) =
  (match x with
  | `Navi_suffix_rep_post_ifco_tail (v1, v2) -> R.Case ("Navi_suffix_rep_post_ifco_tail",
      let v1 = map_navigation_suffix env v1 in
      let v2 =
        R.List (List.map (map_postfix_ifconfig_tail env) v2)
      in
      R.Tuple [v1; v2]
    )
  | `Post_ifco_blk x -> R.Case ("Post_ifco_blk",
      map_postfix_ifconfig_block env x
    )
  )

and map_postfix_ifconfig_tail (env : env) (x : CST.postfix_ifconfig_tail) =
  (match x with
  | `Type_args x -> R.Case ("Type_args",
      map_type_arguments env x
    )
  | `Call_suffix x -> R.Case ("Call_suffix",
      map_call_suffix env x
    )
  | `Post_un_op x -> R.Case ("Post_un_op",
      map_postfix_unary_operator env x
    )
  | `Imme_quest tok -> R.Case ("Imme_quest",
      (* "?" *) token env tok
    )
  )

and map_primary_expression (env : env) (x : CST.primary_expression) =
  (match x with
  | `Tuple_exp (v1, v2, v3, v4, v5, v6) -> R.Case ("Tuple_exp",
      let v1 = (* "(" *) token env v1 in
      let v2 =
        (match v2 with
        | Some (v1, v2) -> R.Option (Some (
            let v1 = map_bound_identifier env v1 in
            let v2 = (* ":" *) token env v2 in
            R.Tuple [v1; v2]
          ))
        | None -> R.Option None)
      in
      let v3 = map_directly_assignable_expression env v3 in
      let v4 =
        R.List (List.map (fun (v1, v2, v3) ->
          let v1 = (* "," *) token env v1 in
          let v2 =
            (match v2 with
            | Some (v1, v2) -> R.Option (Some (
                let v1 = map_bound_identifier env v1 in
                let v2 = (* ":" *) token env v2 in
                R.Tuple [v1; v2]
              ))
            | None -> R.Option None)
          in
          let v3 = map_directly_assignable_expression env v3 in
          R.Tuple [v1; v2; v3]
        ) v4)
      in
      let v5 =
        (match v5 with
        | Some tok -> R.Option (Some (
            (* "," *) token env tok
          ))
        | None -> R.Option None)
      in
      let v6 = (* ")" *) token env v6 in
      R.Tuple [v1; v2; v3; v4; v5; v6]
    )
  | `Basic_lit x -> R.Case ("Basic_lit",
      map_basic_literal env x
    )
  | `Lambda_lit x -> R.Case ("Lambda_lit",
      map_lambda_literal env x
    )
  | `Spec_lit (v1, v2) -> R.Case ("Spec_lit",
      let v1 = (* hash_symbol_custom *) token env v1 in
      let v2 =
        (match v2 with
        | `File_8c7dd92 tok -> R.Case ("File_8c7dd92",
            (* "file" *) token env tok
          )
        | `FileID tok -> R.Case ("FileID",
            (* "fileID" *) token env tok
          )
        | `File_47826ca tok -> R.Case ("File_47826ca",
            (* "filePath" *) token env tok
          )
        | `Line tok -> R.Case ("Line",
            (* "line" *) token env tok
          )
        | `Column tok -> R.Case ("Column",
            (* "column" *) token env tok
          )
        | `Func tok -> R.Case ("Func",
            (* "function" *) token env tok
          )
        | `Dsoh tok -> R.Case ("Dsoh",
            (* "dsohandle" *) token env tok
          )
        )
      in
      R.Tuple [v1; v2]
    )
  | `Play_lit (v1, v2, v3, v4, v5, v6, v7, v8, v9) -> R.Case ("Play_lit",
      let v1 = (* hash_symbol_custom *) token env v1 in
      let v2 =
        (match v2 with
        | `Colo tok -> R.Case ("Colo",
            (* "colorLiteral" *) token env tok
          )
        | `File tok -> R.Case ("File",
            (* "fileLiteral" *) token env tok
          )
        | `Imag tok -> R.Case ("Imag",
            (* "imageLiteral" *) token env tok
          )
        )
      in
      let v3 = (* "(" *) token env v3 in
      let v4 = map_bound_identifier env v4 in
      let v5 = (* ":" *) token env v5 in
      let v6 = map_directly_assignable_expression env v6 in
      let v7 =
        R.List (List.map (fun (v1, v2, v3, v4) ->
          let v1 = (* "," *) token env v1 in
          let v2 = map_bound_identifier env v2 in
          let v3 = (* ":" *) token env v3 in
          let v4 = map_directly_assignable_expression env v4 in
          R.Tuple [v1; v2; v3; v4]
        ) v7)
      in
      let v8 =
        (match v8 with
        | Some tok -> R.Option (Some (
            (* "," *) token env tok
          ))
        | None -> R.Option None)
      in
      let v9 = (* ")" *) token env v9 in
      R.Tuple [v1; v2; v3; v4; v5; v6; v7; v8; v9]
    )
  | `Array_lit (v1, v2, v3) -> R.Case ("Array_lit",
      let v1 = (* "[" *) token env v1 in
      let v2 =
        (match v2 with
        | Some (v1, v2, v3) -> R.Option (Some (
            let v1 = map_directly_assignable_expression env v1 in
            let v2 =
              R.List (List.map (fun (v1, v2) ->
                let v1 = (* "," *) token env v1 in
                let v2 = map_directly_assignable_expression env v2 in
                R.Tuple [v1; v2]
              ) v2)
            in
            let v3 =
              (match v3 with
              | Some tok -> R.Option (Some (
                  (* "," *) token env tok
                ))
              | None -> R.Option None)
            in
            R.Tuple [v1; v2; v3]
          ))
        | None -> R.Option None)
      in
      let v3 = (* "]" *) token env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Dict_lit (v1, v2, v3, v4) -> R.Case ("Dict_lit",
      let v1 = (* "[" *) token env v1 in
      let v2 =
        (match v2 with
        | `COLON tok -> R.Case ("COLON",
            (* ":" *) token env tok
          )
        | `Dict_lit_item_rep_COMMA_dict_lit_item_opt_COMMA (v1, v2, v3) -> R.Case ("Dict_lit_item_rep_COMMA_dict_lit_item_opt_COMMA",
            let v1 = map_dictionary_literal_item env v1 in
            let v2 =
              R.List (List.map (fun (v1, v2) ->
                let v1 = (* "," *) token env v1 in
                let v2 = map_dictionary_literal_item env v2 in
                R.Tuple [v1; v2]
              ) v2)
            in
            let v3 =
              (match v3 with
              | Some tok -> R.Option (Some (
                  (* "," *) token env tok
                ))
              | None -> R.Option None)
            in
            R.Tuple [v1; v2; v3]
          )
        )
      in
      let v3 =
        (match v3 with
        | Some tok -> R.Option (Some (
            (* "," *) token env tok
          ))
        | None -> R.Option None)
      in
      let v4 = (* "]" *) token env v4 in
      R.Tuple [v1; v2; v3; v4]
    )
  | `Self_exp tok -> R.Case ("Self_exp",
      (* "self" *) token env tok
    )
  | `Super_exp v1 -> R.Case ("Super_exp",
      (* "super" *) token env v1
    )
  | `Try_exp x -> R.Case ("Try_exp",
      map_try_expression env x
    )
  | `Await_exp x -> R.Case ("Await_exp",
      map_await_expression env x
    )
  | `Cons_exp (v1, v2) -> R.Case ("Cons_exp",
      let v1 = map_consume_operator env v1 in
      let v2 =
        (match v2 with
        | `Exp x -> R.Case ("Exp",
            map_directly_assignable_expression env x
          )
        | `Call_exp x -> R.Case ("Call_exp",
            map_call_expression env x
          )
        | `Tern_exp x -> R.Case ("Tern_exp",
            map_ternary_expression env x
          )
        )
      in
      R.Tuple [v1; v2]
    )
  | `Unsafe_exp x -> R.Case ("Unsafe_exp",
      map_unsafe_expression env x
    )
  | `Disc_stmt x -> R.Case ("Disc_stmt",
      map_discard_statement env x
    )
  | `Refe_op x -> R.Case ("Refe_op",
      map_referenceable_operator env x
    )
  | `Key_path_exp (v1, v2, v3) -> R.Case ("Key_path_exp",
      let v1 = (* "\\" *) token env v1 in
      let v2 =
        (match v2 with
        | Some x -> R.Option (Some (
            (match x with
            | `Simple_user_type x -> R.Case ("Simple_user_type",
                map_simple_user_type env x
              )
            | `Array_type x -> R.Case ("Array_type",
                map_array_type env x
              )
            | `Dict_type x -> R.Case ("Dict_type",
                map_dictionary_type env x
              )
            )
          ))
        | None -> R.Option None)
      in
      let v3 =
        R.List (List.map (fun (v1, v2) ->
          let v1 = (* "." *) token env v1 in
          let v2 = map_key_path_component env v2 in
          R.Tuple [v1; v2]
        ) v3)
      in
      R.Tuple [v1; v2; v3]
    )
  | `Key_path_str_exp (v1, v2, v3, v4, v5) -> R.Case ("Key_path_str_exp",
      let v1 = (* hash_symbol_custom *) token env v1 in
      let v2 = (* "keyPath" *) token env v2 in
      let v3 = (* "(" *) token env v3 in
      let v4 = map_directly_assignable_expression env v4 in
      let v5 = (* ")" *) token env v5 in
      R.Tuple [v1; v2; v3; v4; v5]
    )
  | `Three_dot_op tok -> R.Case ("Three_dot_op",
      (* "..." *) token env tok
    )
  )

and map_property_declaration (env : env) ((v1, v2) : CST.property_declaration) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = map_modifierless_property_declaration env v2 in
  R.Tuple [v1; v2]

and map_protocol_body (env : env) ((v1, v2, v3) : CST.protocol_body) =
  let v1 = (* "{" *) token env v1 in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_protocol_member_declarations env x
      ))
    | None -> R.Option None)
  in
  let v3 = (* "}" *) token env v3 in
  R.Tuple [v1; v2; v3]

and map_protocol_composition_type (env : env) ((v1, v2) : CST.protocol_composition_type) =
  let v1 = map_unannotated_type env v1 in
  let v2 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "&" *) token env v1 in
      let v2 = map_unannotated_type env v2 in
      R.Tuple [v1; v2]
    ) v2)
  in
  R.Tuple [v1; v2]

and map_protocol_declaration (env : env) ((v1, v2, v3, v4, v5, v6, v7) : CST.protocol_declaration) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = (* "protocol" *) token env v2 in
  let v3 = map_bound_identifier env v3 in
  let v4 =
    (match v4 with
    | Some x -> R.Option (Some (
        map_type_parameters env x
      ))
    | None -> R.Option None)
  in
  let v5 =
    (match v5 with
    | Some (v1, v2) -> R.Option (Some (
        let v1 = (* ":" *) token env v1 in
        let v2 = map_inheritance_specifiers env v2 in
        R.Tuple [v1; v2]
      ))
    | None -> R.Option None)
  in
  let v6 =
    (match v6 with
    | Some x -> R.Option (Some (
        map_type_constraints env x
      ))
    | None -> R.Option None)
  in
  let v7 = map_protocol_body env v7 in
  R.Tuple [v1; v2; v3; v4; v5; v6; v7]

and map_protocol_member_declaration (env : env) (x : CST.protocol_member_declaration) =
  (match x with
  | `Choice_body_func_decl_opt_func_body x -> R.Case ("Choice_body_func_decl_opt_func_body",
      (match x with
      | `Body_func_decl_opt_func_body (v1, v2) -> R.Case ("Body_func_decl_opt_func_body",
          let v1 = map_bodyless_function_declaration env v1 in
          let v2 =
            (match v2 with
            | Some x -> R.Option (Some (
                map_function_body env x
              ))
            | None -> R.Option None)
          in
          R.Tuple [v1; v2]
        )
      | `Init_decl x -> R.Case ("Init_decl",
          map_init_declaration env x
        )
      | `Deinit_decl x -> R.Case ("Deinit_decl",
          map_deinit_declaration env x
        )
      | `Prot_prop_decl x -> R.Case ("Prot_prop_decl",
          map_protocol_property_declaration env x
        )
      | `Typeas_decl x -> R.Case ("Typeas_decl",
          map_typealias_declaration env x
        )
      | `Asso_decl x -> R.Case ("Asso_decl",
          map_associatedtype_declaration env x
        )
      | `Subs_decl x -> R.Case ("Subs_decl",
          map_subscript_declaration env x
        )
      )
    )
  | `Diag x -> R.Case ("Diag",
      map_diagnostic env x
    )
  )

and map_protocol_member_declarations (env : env) ((v1, v2, v3) : CST.protocol_member_declarations) =
  let v1 = map_anon_choice_prot_member_decl_1a989c9 env v1 in
  let v2 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = map_semi env v1 in
      let v2 = map_anon_choice_prot_member_decl_1a989c9 env v2 in
      R.Tuple [v1; v2]
    ) v2)
  in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_semi env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3]

and map_protocol_property_declaration (env : env) ((v1, v2, v3, v4, v5) : CST.protocol_property_declaration) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = map_binding_kind_and_pattern env v2 in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_type_annotation env x
      ))
    | None -> R.Option None)
  in
  let v4 =
    (match v4 with
    | Some x -> R.Option (Some (
        map_type_constraints env x
      ))
    | None -> R.Option None)
  in
  let v5 = map_protocol_property_requirements env v5 in
  R.Tuple [v1; v2; v3; v4; v5]

and map_protocol_property_requirements (env : env) ((v1, v2, v3) : CST.protocol_property_requirements) =
  let v1 = (* "{" *) token env v1 in
  let v2 =
    R.List (List.map (fun x ->
      (match x with
      | `Getter_spec x -> R.Case ("Getter_spec",
          map_getter_specifier env x
        )
      | `Setter_spec x -> R.Case ("Setter_spec",
          map_setter_specifier env x
        )
      )
    ) v2)
  in
  let v3 = (* "}" *) token env v3 in
  R.Tuple [v1; v2; v3]

and map_raw_str_interpolation (env : env) ((v1, v2, v3) : CST.raw_str_interpolation) =
  let v1 = (* pattern \\#*\( *) token env v1 in
  let v2 = map_interpolation_contents env v2 in
  let v3 = (* ")" *) token env v3 in
  R.Tuple [v1; v2; v3]

and map_repeat_while_statement (env : env) ((v1, v2, v3, v4, v5, v6, v7, v8) : CST.repeat_while_statement) =
  let v1 = (* "repeat" *) token env v1 in
  let v2 = (* "{" *) token env v2 in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_statements env x
      ))
    | None -> R.Option None)
  in
  let v4 = (* "}" *) token env v4 in
  let v5 =
    R.List (List.map (token env (* implicit_semi *)) v5)
  in
  let v6 = (* "while" *) token env v6 in
  let v7 = map_if_condition_sequence_item env v7 in
  let v8 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "," *) token env v1 in
      let v2 = map_if_condition_sequence_item env v2 in
      R.Tuple [v1; v2]
    ) v8)
  in
  R.Tuple [v1; v2; v3; v4; v5; v6; v7; v8]

and map_simple_user_type (env : env) ((v1, v2) : CST.simple_user_type) =
  let v1 = map_bound_identifier env v1 in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_type_arguments env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2]

and map_single_modifierless_property_declaration (env : env) ((v1, v2, v3, v4) : CST.single_modifierless_property_declaration) =
  let v1 = map_no_expr_pattern_already_bound env v1 in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_type_annotation env x
      ))
    | None -> R.Option None)
  in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_type_constraints env x
      ))
    | None -> R.Option None)
  in
  let v4 =
    (match v4 with
    | Some x -> R.Option (Some (
        (match x with
        | `Exp_with_will_didset_6031240 x -> R.Case ("Exp_with_will_didset_6031240",
            map_expression_with_willset_didset env x
          )
        | `Exp_with_will_didset_3bae343 x -> R.Case ("Exp_with_will_didset_3bae343",
            map_expression_without_willset_didset env x
          )
        | `Will_didset_blk x -> R.Case ("Will_didset_blk",
            map_willset_didset_block env x
          )
        | `Comp_prop x -> R.Case ("Comp_prop",
            map_computed_property env x
          )
        )
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3; v4]

and map_statements (env : env) ((v1, v2, v3) : CST.statements) =
  let v1 = map_local_statement env v1 in
  let v2 =
    R.List (List.map (fun x ->
      (match x with
      | `Semi_local_stmt (v1, v2) -> R.Case ("Semi_local_stmt",
          let v1 = map_semi env v1 in
          let v2 = map_local_statement env v2 in
          R.Tuple [v1; v2]
        )
      | `Dire x -> R.Case ("Dire",
          map_directive env x
        )
      | `Diag x -> R.Case ("Diag",
          map_diagnostic env x
        )
      )
    ) v2)
  in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_semi env x
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3]

and map_string_literal (env : env) (x : CST.string_literal) =
  (match x with
  | `Line_str_lit (v1, v2, v3) -> R.Case ("Line_str_lit",
      let v1 = (* "\"" *) token env v1 in
      let v2 =
        R.List (List.map (fun x ->
          (match x with
          | `Line_str_content x -> R.Case ("Line_str_content",
              map_line_string_content env x
            )
          | `Interp x -> R.Case ("Interp",
              map_interpolation env x
            )
          )
        ) v2)
      in
      let v3 = (* "\"" *) token env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Multi_line_str_lit (v1, v2, v3) -> R.Case ("Multi_line_str_lit",
      let v1 = (* "\"\"\"" *) token env v1 in
      let v2 =
        R.List (List.map (fun x ->
          (match x with
          | `Multi_line_str_content x -> R.Case ("Multi_line_str_content",
              map_multi_line_string_content env x
            )
          | `Interp x -> R.Case ("Interp",
              map_interpolation env x
            )
          )
        ) v2)
      in
      let v3 = (* "\"\"\"" *) token env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Raw_str_lit (v1, v2) -> R.Case ("Raw_str_lit",
      let v1 =
        R.List (List.map (fun (v1, v2, v3) ->
          let v1 = (* raw_str_part *) token env v1 in
          let v2 = map_raw_str_interpolation env v2 in
          let v3 =
            (match v3 with
            | Some tok -> R.Option (Some (
                (* raw_str_continuing_indicator *) token env tok
              ))
            | None -> R.Option None)
          in
          R.Tuple [v1; v2; v3]
        ) v1)
      in
      let v2 = (* raw_str_end_part *) token env v2 in
      R.Tuple [v1; v2]
    )
  )

and map_subscript_declaration (env : env) ((v1, v2, v3, v4, v5, v6, v7) : CST.subscript_declaration) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = (* "subscript" *) token env v2 in
  let v3 =
    (match v3 with
    | Some x -> R.Option (Some (
        map_type_parameters env x
      ))
    | None -> R.Option None)
  in
  let v4 = map_function_value_parameters env v4 in
  let v5 =
    map_anon_opt_arrow_op_opt_param_modifs_poss_impl_unwr_type_5f1bf49 env v5
  in
  let v6 =
    (match v6 with
    | Some x -> R.Option (Some (
        map_type_constraints env x
      ))
    | None -> R.Option None)
  in
  let v7 = map_computed_property env v7 in
  R.Tuple [v1; v2; v3; v4; v5; v6; v7]

and map_switch_entry (env : env) ((v1, v2, v3, v4, v5) : CST.switch_entry) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 =
    (match v2 with
    | `Case_switch_pat_opt_where_kw_exp_rep_COMMA_switch_pat_opt_where_kw_exp (v1, v2, v3, v4) -> R.Case ("Case_switch_pat_opt_where_kw_exp_rep_COMMA_switch_pat_opt_where_kw_exp",
        let v1 = (* "case" *) token env v1 in
        let v2 = map_switch_pattern env v2 in
        let v3 =
          (match v3 with
          | Some x -> R.Option (Some (
              map_where_clause env x
            ))
          | None -> R.Option None)
        in
        let v4 =
          R.List (List.map (fun (v1, v2, v3) ->
            let v1 = (* "," *) token env v1 in
            let v2 = map_switch_pattern env v2 in
            let v3 =
              (match v3 with
              | Some x -> R.Option (Some (
                  map_where_clause env x
                ))
              | None -> R.Option None)
            in
            R.Tuple [v1; v2; v3]
          ) v4)
        in
        R.Tuple [v1; v2; v3; v4]
      )
    | `Defa_kw tok -> R.Case ("Defa_kw",
        (* default_keyword *) token env tok
      )
    )
  in
  let v3 = (* ":" *) token env v3 in
  let v4 = map_statements env v4 in
  let v5 =
    (match v5 with
    | Some tok -> R.Option (Some (
        (* "fallthrough" *) token env tok
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3; v4; v5]

and map_switch_pattern (env : env) (x : CST.switch_pattern) =
  map_binding_pattern_with_expr env x

and map_switch_statement (env : env) ((v1, v2, v3, v4, v5) : CST.switch_statement) =
  let v1 = (* "switch" *) token env v1 in
  let v2 = map_directly_assignable_expression env v2 in
  let v3 = (* "{" *) token env v3 in
  let v4 =
    R.List (List.map (fun x ->
      (match x with
      | `Switch_entry x -> R.Case ("Switch_entry",
          map_switch_entry env x
        )
      | `Choice_dire_opt_semi (v1, v2) -> R.Case ("Choice_dire_opt_semi",
          let v1 = map_anon_choice_dire_8105695 env v1 in
          let v2 =
            (match v2 with
            | Some x -> R.Option (Some (
                map_semi env x
              ))
            | None -> R.Option None)
          in
          R.Tuple [v1; v2]
        )
      )
    ) v4)
  in
  let v5 = (* "}" *) token env v5 in
  R.Tuple [v1; v2; v3; v4; v5]

and map_ternary_expression (env : env) ((v1, v2, v3, v4, v5) : CST.ternary_expression) =
  let v1 = map_directly_assignable_expression env v1 in
  let v2 = (* "?" *) token env v2 in
  let v3 = map_directly_assignable_expression env v3 in
  let v4 = (* ":" *) token env v4 in
  let v5 = map_expr_hack_at_ternary_binary_suffix env v5 in
  R.Tuple [v1; v2; v3; v4; v5]

and map_throw_statement (env : env) ((v1, v2) : CST.throw_statement) =
  let v1 = (* "throw" *) token env v1 in
  let v2 = map_directly_assignable_expression env v2 in
  R.Tuple [v1; v2]

and map_throws_clause (env : env) ((v1, v2, v3, v4) : CST.throws_clause) =
  let v1 = (* throws_keyword *) token env v1 in
  let v2 = (* "(" *) token env v2 in
  let v3 = map_unannotated_type env v3 in
  let v4 = (* ")" *) token env v4 in
  R.Tuple [v1; v2; v3; v4]

and map_try_expression (env : env) ((v1, v2) : CST.try_expression) =
  let v1 = map_try_operator env v1 in
  let v2 =
    (match v2 with
    | `Exp x -> R.Case ("Exp",
        map_directly_assignable_expression env x
      )
    | `Bin_exp x -> R.Case ("Bin_exp",
        map_binary_expression env x
      )
    | `Call_exp x -> R.Case ("Call_exp",
        map_call_expression env x
      )
    | `Await_exp x -> R.Case ("Await_exp",
        map_await_expression env x
      )
    | `Unsafe_exp x -> R.Case ("Unsafe_exp",
        map_unsafe_expression env x
      )
    | `Tern_exp x -> R.Case ("Tern_exp",
        map_ternary_expression env x
      )
    )
  in
  R.Tuple [v1; v2]

and map_tuple_pattern (env : env) ((v1, v2, v3, v4, v5) : CST.tuple_pattern) =
  let v1 = (* "(" *) token env v1 in
  let v2 = map_tuple_pattern_item env v2 in
  let v3 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "," *) token env v1 in
      let v2 = map_tuple_pattern_item env v2 in
      R.Tuple [v1; v2]
    ) v3)
  in
  let v4 =
    (match v4 with
    | Some tok -> R.Option (Some (
        (* "," *) token env tok
      ))
    | None -> R.Option None)
  in
  let v5 = (* ")" *) token env v5 in
  R.Tuple [v1; v2; v3; v4; v5]

and map_tuple_pattern_item (env : env) (x : CST.tuple_pattern_item) =
  (match x with
  | `Simple_id_COLON_bind_pat_with_expr (v1, v2, v3) -> R.Case ("Simple_id_COLON_bind_pat_with_expr",
      let v1 = map_bound_identifier env v1 in
      let v2 = (* ":" *) token env v2 in
      let v3 = map_switch_pattern env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Bind_pat_with_expr x -> R.Case ("Bind_pat_with_expr",
      map_switch_pattern env x
    )
  )

and map_tuple_type (env : env) (x : CST.tuple_type) =
  (match x with
  | `LPAR_opt_tuple_type_item_rep_COMMA_tuple_type_item_opt_COMMA_RPAR (v1, v2, v3) -> R.Case ("LPAR_opt_tuple_type_item_rep_COMMA_tuple_type_item_opt_COMMA_RPAR",
      let v1 = (* "(" *) token env v1 in
      let v2 =
        (match v2 with
        | Some (v1, v2, v3) -> R.Option (Some (
            let v1 = map_tuple_type_item env v1 in
            let v2 =
              R.List (List.map (fun (v1, v2) ->
                let v1 = (* "," *) token env v1 in
                let v2 = map_tuple_type_item env v2 in
                R.Tuple [v1; v2]
              ) v2)
            in
            let v3 =
              (match v3 with
              | Some tok -> R.Option (Some (
                  (* "," *) token env tok
                ))
              | None -> R.Option None)
            in
            R.Tuple [v1; v2; v3]
          ))
        | None -> R.Option None)
      in
      let v3 = (* ")" *) token env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Paren_type x -> R.Case ("Paren_type",
      map_parenthesized_type env x
    )
  )

and map_tuple_type_item (env : env) ((v1, v2, v3) : CST.tuple_type_item) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_tuple_type_item_identifier env x
      ))
    | None -> R.Option None)
  in
  let v2 =
    (match v2 with
    | Some x -> R.Option (Some (
        map_parameter_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v3 = map_type_ env v3 in
  R.Tuple [v1; v2; v3]

and map_type_ (env : env) ((v1, v2) : CST.type_) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_type_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = map_unannotated_type env v2 in
  R.Tuple [v1; v2]

and map_type_annotation (env : env) ((v1, v2) : CST.type_annotation) =
  let v1 = (* ":" *) token env v1 in
  let v2 = map_possibly_implicitly_unwrapped_type env v2 in
  R.Tuple [v1; v2]

and map_type_arguments (env : env) ((v1, v2, v3, v4, v5) : CST.type_arguments) =
  let v1 = (* "<" *) token env v1 in
  let v2 = map_anon_choice_type_2a7d980 env v2 in
  let v3 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "," *) token env v1 in
      let v2 = map_anon_choice_type_2a7d980 env v2 in
      R.Tuple [v1; v2]
    ) v3)
  in
  let v4 =
    (match v4 with
    | Some tok -> R.Option (Some (
        (* "," *) token env tok
      ))
    | None -> R.Option None)
  in
  let v5 = (* ">" *) token env v5 in
  R.Tuple [v1; v2; v3; v4; v5]

and map_type_casting_pattern (env : env) (x : CST.type_casting_pattern) =
  (match x with
  | `Is_type (v1, v2) -> R.Case ("Is_type",
      let v1 = (* "is" *) token env v1 in
      let v2 = map_type_ env v2 in
      R.Tuple [v1; v2]
    )
  | `Bind_pat_no_expr_as_type (v1, v2, v3) -> R.Case ("Bind_pat_no_expr_as_type",
      let v1 = map_binding_pattern_no_expr env v1 in
      let v2 = (* as_custom *) token env v2 in
      let v3 = map_type_ env v3 in
      R.Tuple [v1; v2; v3]
    )
  )

and map_type_constraint (env : env) (x : CST.type_constraint) =
  (match x with
  | `Inhe_cons (v1, v2, v3, v4) -> R.Case ("Inhe_cons",
      let v1 = R.List (List.map (map_attribute env) v1) in
      let v2 = map_constrained_type env v2 in
      let v3 = (* ":" *) token env v3 in
      let v4 = map_possibly_implicitly_unwrapped_type env v4 in
      R.Tuple [v1; v2; v3; v4]
    )
  | `Equa_cons (v1, v2, v3, v4) -> R.Case ("Equa_cons",
      let v1 = R.List (List.map (map_attribute env) v1) in
      let v2 = map_constrained_type env v2 in
      let v3 =
        (match v3 with
        | `Equal_sign tok -> R.Case ("Equal_sign",
            (* eq_custom *) token env tok
          )
        | `Eq_eq tok -> R.Case ("Eq_eq",
            (* eq_eq_custom *) token env tok
          )
        )
      in
      let v4 = map_type_ env v4 in
      R.Tuple [v1; v2; v3; v4]
    )
  )

and map_type_constraints (env : env) ((v1, v2, v3, v4) : CST.type_constraints) =
  let v1 = (* where_keyword *) token env v1 in
  let v2 = map_type_constraint env v2 in
  let v3 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "," *) token env v1 in
      let v2 = map_type_constraint env v2 in
      R.Tuple [v1; v2]
    ) v3)
  in
  let v4 =
    (match v4 with
    | Some tok -> R.Option (Some (
        (* "," *) token env tok
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2; v3; v4]

and map_type_level_declaration (env : env) (x : CST.type_level_declaration) =
  (match x with
  | `Choice_import_decl x -> R.Case ("Choice_import_decl",
      (match x with
      | `Import_decl x -> R.Case ("Import_decl",
          map_import_declaration env x
        )
      | `Prop_decl x -> R.Case ("Prop_decl",
          map_property_declaration env x
        )
      | `Typeas_decl x -> R.Case ("Typeas_decl",
          map_typealias_declaration env x
        )
      | `Func_decl x -> R.Case ("Func_decl",
          map_function_declaration env x
        )
      | `Init_decl x -> R.Case ("Init_decl",
          map_init_declaration env x
        )
      | `Class_decl x -> R.Case ("Class_decl",
          map_class_declaration env x
        )
      | `Prot_decl x -> R.Case ("Prot_decl",
          map_protocol_declaration env x
        )
      | `Deinit_decl x -> R.Case ("Deinit_decl",
          map_deinit_declaration env x
        )
      | `Subs_decl x -> R.Case ("Subs_decl",
          map_subscript_declaration env x
        )
      | `Op_decl x -> R.Case ("Op_decl",
          map_operator_declaration env x
        )
      | `Prec_group_decl x -> R.Case ("Prec_group_decl",
          map_precedence_group_declaration env x
        )
      | `Asso_decl x -> R.Case ("Asso_decl",
          map_associatedtype_declaration env x
        )
      )
    )
  | `Semg_ellips tok -> R.Case ("Semg_ellips",
      (* "..." *) token env tok
    )
  | `Diag x -> R.Case ("Diag",
      map_diagnostic env x
    )
  )

and map_type_modifiers (env : env) (xs : CST.type_modifiers) =
  R.List (List.map (map_attribute env) xs)

and map_type_pack_expansion (env : env) ((v1, v2) : CST.type_pack_expansion) =
  let v1 = (* "repeat" *) token env v1 in
  let v2 = map_unannotated_type env v2 in
  R.Tuple [v1; v2]

and map_type_parameter (env : env) (x : CST.type_parameter) =
  (match x with
  | `Opt_type_param_modifs_opt_let_type_param_poss_packed_opt_COLON_type (v1, v2, v3, v4) -> R.Case ("Opt_type_param_modifs_opt_let_type_param_poss_packed_opt_COLON_type",
      let v1 =
        (match v1 with
        | Some x -> R.Option (Some (
            map_type_parameter_modifiers env x
          ))
        | None -> R.Option None)
      in
      let v2 =
        (match v2 with
        | Some tok -> R.Option (Some (
            (* "let" *) token env tok
          ))
        | None -> R.Option None)
      in
      let v3 = map_type_parameter_possibly_packed env v3 in
      let v4 =
        (match v4 with
        | Some (v1, v2) -> R.Option (Some (
            let v1 = (* ":" *) token env v1 in
            let v2 = map_type_ env v2 in
            R.Tuple [v1; v2]
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2; v3; v4]
    )
  | `Semg_ellips tok -> R.Case ("Semg_ellips",
      (* "..." *) token env tok
    )
  )

and map_type_parameter_modifiers (env : env) (xs : CST.type_parameter_modifiers) =
  R.List (List.map (map_attribute env) xs)

and map_type_parameter_pack (env : env) ((v1, v2) : CST.type_parameter_pack) =
  let v1 = (* "each" *) token env v1 in
  let v2 = map_unannotated_type env v2 in
  R.Tuple [v1; v2]

and map_type_parameter_possibly_packed (env : env) (x : CST.type_parameter_possibly_packed) =
  (match x with
  | `Simple_id x -> R.Case ("Simple_id",
      map_bound_identifier env x
    )
  | `Type_param_pack x -> R.Case ("Type_param_pack",
      map_type_parameter_pack env x
    )
  )

and map_type_parameters (env : env) ((v1, v2, v3, v4, v5, v6) : CST.type_parameters) =
  let v1 = (* "<" *) token env v1 in
  let v2 = map_type_parameter env v2 in
  let v3 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "," *) token env v1 in
      let v2 = map_type_parameter env v2 in
      R.Tuple [v1; v2]
    ) v3)
  in
  let v4 =
    (match v4 with
    | Some tok -> R.Option (Some (
        (* "," *) token env tok
      ))
    | None -> R.Option None)
  in
  let v5 =
    (match v5 with
    | Some x -> R.Option (Some (
        map_type_constraints env x
      ))
    | None -> R.Option None)
  in
  let v6 = (* ">" *) token env v6 in
  R.Tuple [v1; v2; v3; v4; v5; v6]

and map_typealias_declaration (env : env) ((v1, v2) : CST.typealias_declaration) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = map_modifierless_typealias_declaration env v2 in
  R.Tuple [v1; v2]

and map_unannotated_type (env : env) (x : CST.unannotated_type) =
  (match x with
  | `Choice_user_type x -> R.Case ("Choice_user_type",
      (match x with
      | `User_type x -> R.Case ("User_type",
          map_user_type env x
        )
      | `Tuple_type x -> R.Case ("Tuple_type",
          map_tuple_type env x
        )
      | `Func_type x -> R.Case ("Func_type",
          map_function_type env x
        )
      | `Array_type x -> R.Case ("Array_type",
          map_array_type env x
        )
      | `Dict_type x -> R.Case ("Dict_type",
          map_dictionary_type env x
        )
      | `Opt_type x -> R.Case ("Opt_type",
          map_optional_type env x
        )
      | `Meta x -> R.Case ("Meta",
          map_metatype env x
        )
      | `Brac_qual_type x -> R.Case ("Brac_qual_type",
          map_bracket_qualified_type env x
        )
      | `Opaque_type x -> R.Case ("Opaque_type",
          map_opaque_type env x
        )
      | `Exis_type x -> R.Case ("Exis_type",
          map_existential_type env x
        )
      | `Prot_comp_type x -> R.Case ("Prot_comp_type",
          map_protocol_composition_type env x
        )
      | `Type_param_pack x -> R.Case ("Type_param_pack",
          map_type_parameter_pack env x
        )
      | `Type_pack_expa x -> R.Case ("Type_pack_expa",
          map_type_pack_expansion env x
        )
      | `Supp_cons x -> R.Case ("Supp_cons",
          map_suppressed_constraint env x
        )
      )
    )
  | `Semg_ellips tok -> R.Case ("Semg_ellips",
      (* "..." *) token env tok
    )
  )

and map_unary_expression (env : env) (x : CST.unary_expression) =
  (match x with
  | `Post_exp (v1, v2) -> R.Case ("Post_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = map_postfix_unary_operator env v2 in
      R.Tuple [v1; v2]
    )
  | `Call_exp x -> R.Case ("Call_exp",
      map_call_expression env x
    )
  | `Macro_invo (v1, v2, v3, v4) -> R.Case ("Macro_invo",
      let v1 = (* hash_symbol_custom *) token env v1 in
      let v2 = map_bound_identifier env v2 in
      let v3 =
        (match v3 with
        | Some x -> R.Option (Some (
            (match x with
            | `Type_params x -> R.Case ("Type_params",
                map_type_parameters env x
              )
            | `Type_args x -> R.Case ("Type_args",
                map_type_arguments env x
              )
            )
          ))
        | None -> R.Option None)
      in
      let v4 =
        (match v4 with
        | Some x -> R.Option (Some (
            map_call_suffix env x
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2; v3; v4]
    )
  | `Cons_exp (v1, v2) -> R.Case ("Cons_exp",
      let v1 =
        (match v1 with
        | `Array_type x -> R.Case ("Array_type",
            map_array_type env x
          )
        | `Dict_type x -> R.Case ("Dict_type",
            map_dictionary_type env x
          )
        | `User_type x -> R.Case ("User_type",
            map_user_type env x
          )
        )
      in
      let v2 = map_constructor_suffix env v2 in
      R.Tuple [v1; v2]
    )
  | `Navi_exp (v1, v2) -> R.Case ("Navi_exp",
      let v1 = map_anon_choice_navi_type_exp_28fd4ee env v1 in
      let v2 = map_navigation_suffix env v2 in
      R.Tuple [v1; v2]
    )
  | `Prefix_exp (v1, v2) -> R.Case ("Prefix_exp",
      let v1 = map_prefix_unary_operator env v1 in
      let v2 =
        (match v2 with
        | `Exp x -> R.Case ("Exp",
            map_directly_assignable_expression env x
          )
        | `Choice_async x -> R.Case ("Choice_async",
            (match x with
            | `Async tok -> R.Case ("Async",
                (* "async" *) token env tok
              )
            | `If tok -> R.Case ("If",
                (* "if" *) token env tok
              )
            | `Switch tok -> R.Case ("Switch",
                (* "switch" *) token env tok
              )
            )
          )
        )
      in
      R.Tuple [v1; v2]
    )
  | `As_exp (v1, v2, v3) -> R.Case ("As_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = map_as_operator env v2 in
      let v3 = map_type_ env v3 in
      R.Tuple [v1; v2; v3]
    )
  | `Sele_exp (v1, v2, v3, v4, v5, v6) -> R.Case ("Sele_exp",
      let v1 = (* hash_symbol_custom *) token env v1 in
      let v2 = (* "selector" *) token env v2 in
      let v3 = (* "(" *) token env v3 in
      let v4 =
        (match v4 with
        | Some x -> R.Option (Some (
            (match x with
            | `Gett tok -> R.Case ("Gett",
                (* "getter:" *) token env tok
              )
            | `Sett tok -> R.Case ("Sett",
                (* "setter:" *) token env tok
              )
            )
          ))
        | None -> R.Option None)
      in
      let v5 = map_directly_assignable_expression env v5 in
      let v6 = (* ")" *) token env v6 in
      R.Tuple [v1; v2; v3; v4; v5; v6]
    )
  | `Open_start_range_exp (v1, v2) -> R.Case ("Open_start_range_exp",
      let v1 = map_range_operator env v1 in
      let v2 = map_directly_assignable_expression env v2 in
      R.Tuple [v1; v2]
    )
  | `Open_end_range_exp (v1, v2) -> R.Case ("Open_end_range_exp",
      let v1 = map_directly_assignable_expression env v1 in
      let v2 = (* "..." *) token env v2 in
      R.Tuple [v1; v2]
    )
  | `Post_ifco_exp (v1, v2) -> R.Case ("Post_ifco_exp",
      let v1 = map_anon_choice_navi_type_exp_28fd4ee env v1 in
      let v2 = map_postfix_ifconfig_block env v2 in
      R.Tuple [v1; v2]
    )
  )

and map_universally_allowed_pattern (env : env) (x : CST.universally_allowed_pattern) =
  (match x with
  | `Wild_pat tok -> R.Case ("Wild_pat",
      (* "_" *) token env tok
    )
  | `Tuple_pat x -> R.Case ("Tuple_pat",
      map_tuple_pattern env x
    )
  | `Type_cast_pat x -> R.Case ("Type_cast_pat",
      map_type_casting_pattern env x
    )
  | `Case_pat (v1, v2, v3, v4, v5) -> R.Case ("Case_pat",
      let v1 =
        (match v1 with
        | Some tok -> R.Option (Some (
            (* "case" *) token env tok
          ))
        | None -> R.Option None)
      in
      let v2 =
        (match v2 with
        | Some x -> R.Option (Some (
            map_user_type env x
          ))
        | None -> R.Option None)
      in
      let v3 = (* dot_custom *) token env v3 in
      let v4 = map_bound_identifier env v4 in
      let v5 =
        (match v5 with
        | Some x -> R.Option (Some (
            map_tuple_pattern env x
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2; v3; v4; v5]
    )
  )

and map_unsafe_expression (env : env) ((v1, v2) : CST.unsafe_expression) =
  let v1 = (* "unsafe" *) token env v1 in
  let v2 =
    (match v2 with
    | `Exp x -> R.Case ("Exp",
        map_directly_assignable_expression env x
      )
    | `Call_exp x -> R.Case ("Call_exp",
        map_call_expression env x
      )
    | `Try_exp x -> R.Case ("Try_exp",
        map_try_expression env x
      )
    | `Await_exp x -> R.Case ("Await_exp",
        map_await_expression env x
      )
    | `Tern_exp x -> R.Case ("Tern_exp",
        map_ternary_expression env x
      )
    )
  in
  R.Tuple [v1; v2]

and map_user_type (env : env) ((v1, v2) : CST.user_type) =
  let v1 = map_simple_user_type env v1 in
  let v2 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* dot_custom *) token env v1 in
      let v2 = map_simple_user_type env v2 in
      R.Tuple [v1; v2]
    ) v2)
  in
  R.Tuple [v1; v2]

and map_value_argument (env : env) ((v1, v2) : CST.value_argument) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_type_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 =
    (match v2 with
    | `Rep1_value_arg_label_COLON xs -> R.Case ("Rep1_value_arg_label_COLON",
        R.List (List.map (fun (v1, v2) ->
          let v1 = map_value_argument_label env v1 in
          let v2 = (* ":" *) token env v2 in
          R.Tuple [v1; v2]
        ) xs)
      )
    | `Opt_value_arg_label_COLON_exp (v1, v2) -> R.Case ("Opt_value_arg_label_COLON_exp",
        let v1 =
          (match v1 with
          | Some (v1, v2) -> R.Option (Some (
              let v1 = map_value_argument_label env v1 in
              let v2 = (* ":" *) token env v2 in
              R.Tuple [v1; v2]
            ))
          | None -> R.Option None)
        in
        let v2 = map_directly_assignable_expression env v2 in
        R.Tuple [v1; v2]
      )
    )
  in
  R.Tuple [v1; v2]

and map_value_arguments (env : env) (v1 : CST.value_arguments) =
  (match v1 with
  | `LPAR_opt_value_arg_rep_COMMA_value_arg_opt_COMMA_RPAR x -> R.Case ("LPAR_opt_value_arg_rep_COMMA_value_arg_opt_COMMA_RPAR",
      map_constructor_value_arguments env x
    )
  | `LBRACK_opt_value_arg_rep_COMMA_value_arg_opt_COMMA_RBRACK (v1, v2, v3) -> R.Case ("LBRACK_opt_value_arg_rep_COMMA_value_arg_opt_COMMA_RBRACK",
      let v1 = (* "[" *) token env v1 in
      let v2 =
        (match v2 with
        | Some x -> R.Option (Some (
            map_interpolation_contents env x
          ))
        | None -> R.Option None)
      in
      let v3 = (* "]" *) token env v3 in
      R.Tuple [v1; v2; v3]
    )
  )

and map_value_pack_expansion (env : env) ((v1, v2) : CST.value_pack_expansion) =
  let v1 = (* "repeat" *) token env v1 in
  let v2 = map_directly_assignable_expression env v2 in
  R.Tuple [v1; v2]

and map_value_parameter_pack (env : env) ((v1, v2) : CST.value_parameter_pack) =
  let v1 = (* "each" *) token env v1 in
  let v2 = map_directly_assignable_expression env v2 in
  R.Tuple [v1; v2]

and map_where_clause (env : env) ((v1, v2) : CST.where_clause) =
  let v1 = (* where_keyword *) token env v1 in
  let v2 = map_directly_assignable_expression env v2 in
  R.Tuple [v1; v2]

and map_while_statement (env : env) ((v1, v2, v3, v4, v5, v6) : CST.while_statement) =
  let v1 = (* "while" *) token env v1 in
  let v2 = map_if_condition_sequence_item env v2 in
  let v3 =
    R.List (List.map (fun (v1, v2) ->
      let v1 = (* "," *) token env v1 in
      let v2 = map_if_condition_sequence_item env v2 in
      R.Tuple [v1; v2]
    ) v3)
  in
  let v4 = (* "{" *) token env v4 in
  let v5 =
    (match v5 with
    | Some x -> R.Option (Some (
        map_statements env x
      ))
    | None -> R.Option None)
  in
  let v6 = (* "}" *) token env v6 in
  R.Tuple [v1; v2; v3; v4; v5; v6]

and map_willset_clause (env : env) ((v1, v2, v3, v4) : CST.willset_clause) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = (* "willSet" *) token env v2 in
  let v3 =
    (match v3 with
    | Some (v1, v2, v3) -> R.Option (Some (
        let v1 = (* "(" *) token env v1 in
        let v2 = map_bound_identifier env v2 in
        let v3 = (* ")" *) token env v3 in
        R.Tuple [v1; v2; v3]
      ))
    | None -> R.Option None)
  in
  let v4 = map_function_body env v4 in
  R.Tuple [v1; v2; v3; v4]

and map_willset_didset_block (env : env) ((v1, v2, v3, v4, v5, v6) : CST.willset_didset_block) =
  let v1 = (* "{" *) token env v1 in
  let v2 = map_anon_rep_choice_dire_opt_semi_0223c1c env v2 in
  let v3 =
    (match v3 with
    | `Will_clause x -> R.Case ("Will_clause",
        map_willset_clause env x
      )
    | `Didset_clause x -> R.Case ("Didset_clause",
        map_didset_clause env x
      )
    )
  in
  let v4 =
    (match v4 with
    | Some x -> R.Option (Some (
        map_semi env x
      ))
    | None -> R.Option None)
  in
  let v5 =
    R.List (List.map (fun (v1, v2) ->
      let v1 =
        (match v1 with
        | `Will_clause x -> R.Case ("Will_clause",
            map_willset_clause env x
          )
        | `Didset_clause x -> R.Case ("Didset_clause",
            map_didset_clause env x
          )
        | `Dire x -> R.Case ("Dire",
            map_directive env x
          )
        | `Diag x -> R.Case ("Diag",
            map_diagnostic env x
          )
        )
      in
      let v2 =
        (match v2 with
        | Some x -> R.Option (Some (
            map_semi env x
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2]
    ) v5)
  in
  let v6 = (* "}" *) token env v6 in
  R.Tuple [v1; v2; v3; v4; v5; v6]

let map_macro_head (env : env) ((v1, v2) : CST.macro_head) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_modifiers env x
      ))
    | None -> R.Option None)
  in
  let v2 = (* "macro" *) token env v2 in
  R.Tuple [v1; v2]

let map_macro_signature (env : env) ((v1, v2) : CST.macro_signature) =
  let v1 = map_function_value_parameters env v1 in
  let v2 =
    (match v2 with
    | Some (v1, v2) -> R.Option (Some (
        let v1 = (* arrow_operator_custom *) token env v1 in
        let v2 = map_unannotated_type env v2 in
        R.Tuple [v1; v2]
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2]

let map_external_macro_definition (env : env) ((v1, v2, v3) : CST.external_macro_definition) =
  let v1 = (* hash_symbol_custom *) token env v1 in
  let v2 = (* "externalMacro" *) token env v2 in
  let v3 =
    map_expr_hack_at_ternary_binary_call_suffix env v3
  in
  R.Tuple [v1; v2; v3]

let map_macro_definition (env : env) ((v1, v2) : CST.macro_definition) =
  let v1 = (* eq_custom *) token env v1 in
  let v2 =
    (match v2 with
    | `Exp x -> R.Case ("Exp",
        map_directly_assignable_expression env x
      )
    | `Exte_macro_defi x -> R.Case ("Exte_macro_defi",
        map_external_macro_definition env x
      )
    )
  in
  R.Tuple [v1; v2]

let map_global_declaration (env : env) (x : CST.global_declaration) =
  (match x with
  | `Import_decl x -> R.Case ("Import_decl",
      map_import_declaration env x
    )
  | `Prop_decl x -> R.Case ("Prop_decl",
      map_property_declaration env x
    )
  | `Typeas_decl x -> R.Case ("Typeas_decl",
      map_typealias_declaration env x
    )
  | `Func_decl x -> R.Case ("Func_decl",
      map_function_declaration env x
    )
  | `Init_decl x -> R.Case ("Init_decl",
      map_init_declaration env x
    )
  | `Class_decl x -> R.Case ("Class_decl",
      map_class_declaration env x
    )
  | `Prot_decl x -> R.Case ("Prot_decl",
      map_protocol_declaration env x
    )
  | `Op_decl x -> R.Case ("Op_decl",
      map_operator_declaration env x
    )
  | `Prec_group_decl x -> R.Case ("Prec_group_decl",
      map_precedence_group_declaration env x
    )
  | `Asso_decl x -> R.Case ("Asso_decl",
      map_associatedtype_declaration env x
    )
  | `Macro_decl (v1, v2, v3, v4, v5, v6) -> R.Case ("Macro_decl",
      let v1 = map_macro_head env v1 in
      let v2 = map_bound_identifier env v2 in
      let v3 =
        (match v3 with
        | Some x -> R.Option (Some (
            map_type_parameters env x
          ))
        | None -> R.Option None)
      in
      let v4 = map_macro_signature env v4 in
      let v5 =
        (match v5 with
        | Some x -> R.Option (Some (
            map_macro_definition env x
          ))
        | None -> R.Option None)
      in
      let v6 =
        (match v6 with
        | Some x -> R.Option (Some (
            map_type_constraints env x
          ))
        | None -> R.Option None)
      in
      R.Tuple [v1; v2; v3; v4; v5; v6]
    )
  )

let map_top_level_statement (env : env) (x : CST.top_level_statement) =
  (match x with
  | `Choice_exp x -> R.Case ("Choice_exp",
      (match x with
      | `Exp x -> R.Case ("Exp",
          map_directly_assignable_expression env x
        )
      | `Global_decl x -> R.Case ("Global_decl",
          map_global_declaration env x
        )
      | `Labe_stmt x -> R.Case ("Labe_stmt",
          map_labeled_statement env x
        )
      | `Throw_stmt x -> R.Case ("Throw_stmt",
          map_throw_statement env x
        )
      )
    )
  | `Dire x -> R.Case ("Dire",
      map_directive env x
    )
  | `Diag x -> R.Case ("Diag",
      map_diagnostic env x
    )
  )

let map_source_file (env : env) ((v1, v2) : CST.source_file) =
  let v1 =
    (match v1 with
    | Some x -> R.Option (Some (
        map_shebang_line env x
      ))
    | None -> R.Option None)
  in
  let v2 =
    (match v2 with
    | Some (v1, v2, v3) -> R.Option (Some (
        let v1 = map_top_level_statement env v1 in
        let v2 =
          R.List (List.map (fun (v1, v2) ->
            let v1 = map_semi env v1 in
            let v2 = map_top_level_statement env v2 in
            R.Tuple [v1; v2]
          ) v2)
        in
        let v3 =
          (match v3 with
          | Some x -> R.Option (Some (
              map_semi env x
            ))
          | None -> R.Option None)
        in
        R.Tuple [v1; v2; v3]
      ))
    | None -> R.Option None)
  in
  R.Tuple [v1; v2]

let map_comment (env : env) (tok : CST.comment) =
  (* comment *) token env tok

let dump_tree root =
  map_source_file () root
  |> Tree_sitter_run.Raw_tree.to_channel stdout

let map_extra (env : env) (x : CST.extra) =
  match x with
  | `Comment (_loc, x) -> ("comment", "comment", map_comment env x)
  | `Multiline_comment (_loc, x) -> ("multiline_comment", "multiline_comment", map_multiline_comment env x)

let dump_extras (extras : CST.extras) =
  List.iter (fun extra ->
    let ts_rule_name, ocaml_type_name, raw_tree = map_extra () extra in
    let details =
      if ocaml_type_name <> ts_rule_name then
        Printf.sprintf " (OCaml type '%s')" ocaml_type_name
      else
        ""
    in
    Printf.printf "%s%s:\n" ts_rule_name details;
    Tree_sitter_run.Raw_tree.to_channel stdout raw_tree
  ) extras
