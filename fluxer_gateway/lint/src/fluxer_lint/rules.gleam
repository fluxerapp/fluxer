// SPDX-License-Identifier: AGPL-3.0-or-later

import glance.{type Clause, type Expression, type Pattern, type Statement}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set
import gleam/string

pub type Finding {
  Finding(offset: Int, rule: String, message: String)
}

type Child {
  Child(expression: Expression, nests: Bool)
}

type Deepest {
  Deepest(depth: Int, offset: Int)
}

pub fn check(module: glance.Module, max_depth: Int) -> List(Finding) {
  list.flat_map(module.functions, fn(definition) {
    check_function(definition.definition, max_depth)
  })
}

fn check_function(function: glance.Function, max_depth: Int) -> List(Finding) {
  let roots = list.flat_map(function.body, statement_expressions)
  let nodes = list.flat_map(roots, descendants)
  let depth = statements_depth(function.body)
  let rungs =
    list.flat_map(nodes, fn(node) {
      list.append(
        ladder_rungs(node, is_bool_case, "bool_case_ladder"),
        ladder_rungs(node, is_passthrough_case, "passthrough_case_ladder"),
      )
    })
    |> set.from_list
  let local =
    list.flat_map(nodes, node_findings)
    |> list.filter(fn(finding) {
      !set.contains(rungs, #(finding.rule, finding.offset))
    })
  let statements =
    list.flat_map(function.body, statement_findings)
    |> list.append(list.flat_map(nodes, nested_statement_findings))
  case depth.depth > max_depth {
    True -> [depth_finding(function.name, depth, max_depth), ..local]
    False -> local
  }
  |> list.append(statements)
}

fn depth_finding(name: String, depth: Deepest, max_depth: Int) -> Finding {
  Finding(
    depth.offset,
    "max_depth",
    name
      <> " nests case, fn and block "
      <> int.to_string(depth.depth)
      <> " levels deep, the limit is "
      <> int.to_string(max_depth),
  )
}

fn statement_expressions(statement: Statement) -> List(Expression) {
  case statement {
    glance.Use(function:, ..) -> [function]
    glance.Assignment(
      kind: glance.LetAssert(message: Some(message)),
      value:,
      ..,
    ) -> [value, message]
    glance.Assignment(value:, ..) -> [value]
    glance.Assert(expression:, message: Some(message), ..) -> [
      expression,
      message,
    ]
    glance.Assert(expression:, message: None, ..) -> [expression]
    glance.Expression(expression) -> [expression]
  }
}

fn optional(expression: Option(Expression), nests: Bool) -> List(Child) {
  case expression {
    Some(expression) -> [Child(expression, nests)]
    None -> []
  }
}

fn fields(items: List(glance.Field(Expression))) -> List(Child) {
  list.filter_map(items, fn(field) {
    case field {
      glance.LabelledField(item:, ..) | glance.UnlabelledField(item:) ->
        Ok(Child(item, False))
      glance.ShorthandField(..) -> Error(Nil)
    }
  })
}

fn nested_statements(statements: List(Statement)) -> List(Child) {
  list.flat_map(statements, statement_expressions)
  |> list.map(Child(_, True))
}

fn clause_children(clause: Clause) -> List(Child) {
  let body = case clause.body {
    glance.Block(statements:, ..) -> nested_statements(statements)
    body -> [Child(body, True)]
  }
  list.append(optional(clause.guard, True), body)
}

fn flat(expressions: List(Expression)) -> List(Child) {
  list.map(expressions, Child(_, False))
}

fn children(expression: Expression) -> List(Child) {
  case expression {
    glance.Block(statements:, ..) | glance.Fn(body: statements, ..) ->
      nested_statements(statements)
    glance.Case(subjects:, clauses:, ..) ->
      list.append(flat(subjects), list.flat_map(clauses, clause_children))
    glance.NegateInt(value:, ..) | glance.NegateBool(value:, ..) ->
      flat([value])
    glance.Panic(message:, ..) | glance.Todo(message:, ..) ->
      optional(message, False)
    glance.Tuple(elements:, ..) -> flat(elements)
    glance.List(elements:, rest:, ..) ->
      list.append(flat(elements), optional(rest, False))
    glance.RecordUpdate(record:, fields: updates, ..) -> [
      Child(record, False),
      ..list.flat_map(updates, fn(update) { optional(update.item, False) })
    ]
    glance.FieldAccess(container:, ..) -> flat([container])
    glance.TupleIndex(tuple:, ..) -> flat([tuple])
    glance.Call(function:, arguments:, ..) -> [
      Child(function, False),
      ..fields(arguments)
    ]
    glance.FnCapture(function:, arguments_before:, arguments_after:, ..) -> [
      Child(function, False),
      ..list.append(fields(arguments_before), fields(arguments_after))
    ]
    glance.BitString(segments:, ..) ->
      flat(list.map(segments, fn(segment) { segment.0 }))
    glance.BinaryOperator(left:, right:, ..) -> flat([left, right])
    glance.Echo(expression: inner, message:, ..) ->
      list.append(optional(inner, False), optional(message, False))
    glance.Int(..)
    | glance.Float(..)
    | glance.String(..)
    | glance.Variable(..) -> []
  }
}

fn descendants(expression: Expression) -> List(Expression) {
  [
    expression,
    ..list.flat_map(children(expression), fn(child) {
      descendants(child.expression)
    })
  ]
}

fn deeper(a: Deepest, b: Deepest) -> Deepest {
  case b.depth > a.depth {
    True -> b
    False -> a
  }
}

fn child_depth(parent: Expression, child: Child) -> Deepest {
  let inner = expression_depth(child.expression)
  case child.nests, inner.depth {
    False, _ -> inner
    True, 0 -> Deepest(1, parent.location.start)
    True, depth -> Deepest(depth + 1, inner.offset)
  }
}

fn expression_depth(expression: Expression) -> Deepest {
  children(expression)
  |> list.map(child_depth(expression, _))
  |> list.fold(Deepest(0, expression.location.start), deeper)
}

fn statements_depth(statements: List(Statement)) -> Deepest {
  list.flat_map(statements, statement_expressions)
  |> list.map(expression_depth)
  |> list.fold(Deepest(0, 0), deeper)
}

fn bool_pattern(pattern: Pattern) -> Option(Bool) {
  case pattern {
    glance.PatternVariant(module: None, constructor: "True", ..) -> Some(True)
    glance.PatternVariant(module: None, constructor: "False", ..) -> Some(False)
    _ -> None
  }
}

fn is_bool_or_discard(pattern: Pattern) -> Bool {
  case pattern, bool_pattern(pattern) {
    glance.PatternDiscard(..), _ -> True
    _, Some(_) -> True
    _, None -> False
  }
}

fn is_bool_case(expression: Expression) -> Bool {
  case expression {
    glance.Case(clauses:, ..) -> {
      let patterns =
        list.flat_map(clauses, fn(clause) { list.flatten(clause.patterns) })
      list.all(patterns, is_bool_or_discard)
      && list.any(patterns, fn(pattern) { bool_pattern(pattern) != None })
    }
    _ -> False
  }
}

fn is_passthrough(clause: Clause) -> Bool {
  case clause.patterns, clause.guard, clause.body {
    [
      [
        glance.PatternVariant(
          module: None,
          constructor: "Error",
          arguments: [glance.UnlabelledField(glance.PatternVariable(name:, ..))],
          ..,
        ),
      ],
    ],
      None,
      glance.Call(
        function: glance.Variable(name: "Error", ..),
        arguments: [glance.UnlabelledField(glance.Variable(name: returned, ..))],
        ..,
      )
    -> name == returned
    [[glance.PatternVariant(module: None, constructor: "None", ..)]],
      None,
      glance.Variable(name: "None", ..)
    -> True
    _, _, _ -> False
  }
}

fn is_passthrough_case(expression: Expression) -> Bool {
  case expression {
    glance.Case(subjects: [_], clauses:, ..) ->
      list.any(clauses, is_passthrough)
    _ -> False
  }
}

fn branch_case(body: Expression, loose: Bool) -> Option(Expression) {
  case body {
    glance.Case(..) -> Some(body)
    glance.Block(statements: [glance.Expression(inner)], ..) ->
      branch_case(inner, loose)
    glance.Block(statements: [_, _, ..] as statements, ..) if loose ->
      case list.last(statements) {
        Ok(glance.Expression(inner)) -> branch_case(inner, loose)
        _ -> None
      }
    _ -> None
  }
}

fn rungs(
  expression: Expression,
  kind: fn(Expression) -> Bool,
  loose: Bool,
) -> List(Expression) {
  case expression {
    glance.Case(clauses:, ..) ->
      list.filter_map(clauses, fn(clause) {
        option.to_result(branch_case(clause.body, loose), Nil)
      })
      |> list.filter(kind)
    _ -> []
  }
}

fn ladder_height(
  expression: Expression,
  kind: fn(Expression) -> Bool,
  loose: Bool,
) -> Int {
  rungs(expression, kind, loose)
  |> list.map(ladder_height(_, kind, loose))
  |> list.fold(0, int.max)
  |> int.add(1)
}

fn reported_height(
  expression: Expression,
  kind: fn(Expression) -> Bool,
) -> Int {
  let strict = ladder_height(expression, kind, False)
  let loose = ladder_height(expression, kind, True)
  case strict > 1, loose > 2 {
    True, _ -> strict
    False, True -> loose
    False, False -> 0
  }
}

fn ladder_rungs(
  expression: Expression,
  kind: fn(Expression) -> Bool,
  rule: String,
) -> List(#(String, Int)) {
  let loose = kind(expression) && ladder_height(expression, kind, True) > 2
  case kind(expression) {
    True ->
      list.append(rungs(expression, kind, False), case loose {
        True -> rungs(expression, kind, True)
        False -> []
      })
      |> list.map(fn(rung) { #(rule, rung.location.start) })
    False -> []
  }
}

fn node_findings(expression: Expression) -> List(Finding) {
  list.flatten([
    bool_case_ladder(expression),
    passthrough_case_ladder(expression),
    redundant_bool_case(expression),
    bool_literal_compare(expression),
    single_clause_case(expression),
    panic_used(expression),
    todo_used(expression),
    message_syntax_scan(expression),
  ])
}

fn ladder(
  expression: Expression,
  kind: fn(Expression) -> Bool,
  rule: String,
  advice: String,
) -> List(Finding) {
  case kind(expression) && reported_height(expression, kind) > 0 {
    False -> []
    True -> [
      Finding(
        expression.location.start,
        rule,
        int.to_string(reported_height(expression, kind)) <> advice,
      ),
    ]
  }
}

fn bool_case_ladder(expression: Expression) -> List(Finding) {
  ladder(
    expression,
    is_bool_case,
    "bool_case_ladder",
    " nested cases on Bool, use one multi-subject case or bool.guard",
  )
}

fn passthrough_case_ladder(expression: Expression) -> List(Finding) {
  ladder(
    expression,
    is_passthrough_case,
    "passthrough_case_ladder",
    " nested cases that pass Error or None through, use result.try or option.then",
  )
}

fn bool_literal(expression: Expression) -> Option(Bool) {
  case expression {
    glance.Variable(name: "True", ..) -> Some(True)
    glance.Variable(name: "False", ..) -> Some(False)
    _ -> None
  }
}

fn clause_bool(clause: Clause) -> Option(#(Option(Bool), Bool)) {
  case clause.patterns, clause.guard, bool_literal(clause.body) {
    [[pattern]], None, Some(result) -> Some(#(bool_pattern(pattern), result))
    _, _, _ -> None
  }
}

fn redundant_bool_case(expression: Expression) -> List(Finding) {
  let arms = case expression {
    glance.Case(subjects: [_], clauses: [first, second], ..) -> #(
      clause_bool(first),
      clause_bool(second),
    )
    _ -> #(None, None)
  }
  case arms {
    #(Some(#(Some(pattern), result)), Some(#(_, other))) if result != other -> [
      Finding(
        expression.location.start,
        "redundant_bool_case",
        case pattern == result {
          True -> "case returns its Bool subject, use the subject directly"
          False -> "case returns the negated Bool subject, use !subject"
        },
      ),
    ]
    _ -> []
  }
}

fn bool_literal_compare(expression: Expression) -> List(Finding) {
  case expression {
    glance.BinaryOperator(name: glance.Eq, left:, right:, ..)
    | glance.BinaryOperator(name: glance.NotEq, left:, right:, ..) ->
      case bool_literal(left), bool_literal(right) {
        None, None -> []
        _, _ -> [
          Finding(
            expression.location.start,
            "bool_literal_compare",
            "comparison with a Bool literal, use the value or !value",
          ),
        ]
      }
    _ -> []
  }
}

fn is_variant(pattern: Pattern) -> Bool {
  case pattern {
    glance.PatternVariant(..) -> True
    glance.PatternAssignment(pattern:, ..) -> is_variant(pattern)
    _ -> False
  }
}

fn single_clause_patterns(expression: Expression) -> List(Pattern) {
  case expression {
    glance.Case(
      clauses: [glance.Clause(patterns: [patterns], guard: None, ..)],
      ..,
    ) -> patterns
    _ -> []
  }
}

fn single_clause_case(expression: Expression) -> List(Finding) {
  let patterns = single_clause_patterns(expression)
  case patterns != [] && !list.any(patterns, is_variant) {
    True -> [
      Finding(
        expression.location.start,
        "single_clause_case",
        "case with one clause and no guard, use let",
      ),
    ]
    False -> []
  }
}

fn panic_used(expression: Expression) -> List(Finding) {
  case expression {
    glance.Panic(..) -> [
      Finding(
        expression.location.start,
        "no_panic",
        "panic in production code, return a Result",
      ),
    ]
    _ -> []
  }
}

const message_syntax_markers = ["<@", "<#", "<:", "<a:", "<t:", "||", "```"]

fn message_syntax_scan(expression: Expression) -> List(Finding) {
  case scans_message_syntax(expression) {
    True -> [
      Finding(
        expression.location.start,
        "no_message_syntax_scan",
        "message syntax literal passed to a call, read message text through the markdown parser NIF",
      ),
    ]
    False -> []
  }
}

fn scans_message_syntax(expression: Expression) -> Bool {
  case expression {
    glance.Call(arguments:, ..) ->
      list.any(fields(arguments), is_message_syntax_literal)
    _ -> False
  }
}

fn is_message_syntax_literal(child: Child) -> Bool {
  case child.expression {
    glance.String(value:, ..) ->
      list.any(message_syntax_markers, string.contains(value, _))
    _ -> False
  }
}

fn todo_used(expression: Expression) -> List(Finding) {
  case expression {
    glance.Todo(..) -> [
      Finding(expression.location.start, "no_todo", "todo left in the code"),
    ]
    _ -> []
  }
}

fn statement_findings(statement: Statement) -> List(Finding) {
  case statement {
    glance.Assignment(kind: glance.LetAssert(..), location:, ..) -> [
      Finding(
        location.start,
        "no_assert",
        "let assert in production code, return a Result",
      ),
    ]
    glance.Assert(location:, ..) -> [
      Finding(
        location.start,
        "no_assert",
        "assert in production code, return a Result",
      ),
    ]
    _ -> []
  }
}

fn nested_statement_findings(expression: Expression) -> List(Finding) {
  case expression {
    glance.Block(statements:, ..) | glance.Fn(body: statements, ..) ->
      list.flat_map(statements, statement_findings)
    glance.Case(clauses:, ..) ->
      list.flat_map(clauses, fn(clause) {
        case clause.body {
          glance.Block(statements:, ..) ->
            list.flat_map(statements, statement_findings)
          _ -> []
        }
      })
    _ -> []
  }
}
