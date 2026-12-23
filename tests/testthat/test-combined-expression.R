library(testthat)

# =============================================================================
# FEAT-02 step 2: the Combined Filter expression (R/puzzlecore_combine.R).
# Operands are filter names (FILTER_NAME_PATTERN); | is union, & intersection,
# - "A but not B". Brackets group terms and each bracket level uses one
# operator: a same-operator chain needs no brackets (A - B - C = (A - B) - C),
# any mix is refused with two readings. The tree is the parse result;
# format_combined_expression() its canonical text.
# =============================================================================

parse_expr <- function(text) puzzleapp:::parse_combined_expression(text)
format_expr <- function(tree) puzzleapp:::format_combined_expression(tree)
leaf <- function(name) list(name = name)
node <- function(op, ...) list(op = op, args = list(...))

# The refusal of `text`: class combined_expression_error, no call, and every
# phrase in `...` in its message.
expect_refused <- function(text, ...) {
  e <- expect_error(parse_expr(text), class = "combined_expression_error")
  expect_null(conditionCall(e))
  for (phrase in c(...)) expect_match(conditionMessage(e), phrase, fixed = TRUE, info = deparse(text))
  invisible(conditionMessage(e))
}

# Accepted text -> tree and canonical text.
accepted <- list(
  list(text = "A.tsv", tree = leaf("A.tsv"), canonical = "A.tsv"),
  list(text = "((A))", tree = leaf("A"), canonical = "A"),
  list(text = "A | B", tree = node("|", leaf("A"), leaf("B")), canonical = "A | B"),
  list(text = "A|B", tree = node("|", leaf("A"), leaf("B")), canonical = "A | B"),
  list(text = "A\t|\tB\n", tree = node("|", leaf("A"), leaf("B")), canonical = "A | B"),
  list(text = "A-B", tree = node("-", leaf("A"), leaf("B")), canonical = "A - B"),
  list(text = "A | A", tree = node("|", leaf("A"), leaf("A")), canonical = "A | A"),
  list(text = "B | A", tree = node("|", leaf("B"), leaf("A")), canonical = "B | A"),
  list(text = "A | B | C", tree = node("|", leaf("A"), leaf("B"), leaf("C")), canonical = "A | B | C"),
  list(text = "(A | B) | C", tree = node("|", leaf("A"), leaf("B"), leaf("C")), canonical = "A | B | C"),
  list(text = "A | (B | C)", tree = node("|", leaf("A"), leaf("B"), leaf("C")), canonical = "A | B | C"),
  list(text = "A & (B & C)", tree = node("&", leaf("A"), leaf("B"), leaf("C")), canonical = "A & B & C"),
  list(text = "A - B - C", tree = node("-", leaf("A"), leaf("B"), leaf("C")), canonical = "A - B - C"),
  list(text = "(A - B) - C", tree = node("-", leaf("A"), leaf("B"), leaf("C")), canonical = "A - B - C"),
  list(text = "A - (B - C)", tree = node("-", leaf("A"), node("-", leaf("B"), leaf("C"))), canonical = "A - (B - C)"),
  list(text = "(A & B) | C", tree = node("|", node("&", leaf("A"), leaf("B")), leaf("C")), canonical = "(A & B) | C"),
  list(text = "A | (B & C)", tree = node("|", leaf("A"), node("&", leaf("B"), leaf("C"))), canonical = "A | (B & C)"),
  list(text = "(A | B) - C", tree = node("-", node("|", leaf("A"), leaf("B")), leaf("C")), canonical = "(A | B) - C"),
  list(text = "A - (B | C)", tree = node("-", leaf("A"), node("|", leaf("B"), leaf("C"))), canonical = "A - (B | C)"),
  list(text = "A | (B - C)", tree = node("|", leaf("A"), node("-", leaf("B"), leaf("C"))), canonical = "A | (B - C)"),
  list(text = "(A & B) - C", tree = node("-", node("&", leaf("A"), leaf("B")), leaf("C")), canonical = "(A & B) - C"),
  list(text = "2x.tsv | a.tsv", tree = node("|", leaf("2x.tsv"), leaf("a.tsv")), canonical = "2x.tsv | a.tsv"),
  list(text = "a.tsv & A.tsv", tree = node("&", leaf("a.tsv"), leaf("A.tsv")), canonical = "a.tsv & A.tsv"),
  list(text = " ( AD_mendeliome.tsv|SV2.tsv | SV3.tsv ) -CH.tsv ",
       tree = node("-", node("|", leaf("AD_mendeliome.tsv"), leaf("SV2.tsv"), leaf("SV3.tsv")), leaf("CH.tsv")),
       canonical = "(AD_mendeliome.tsv | SV2.tsv | SV3.tsv) - CH.tsv")
)

# -----------------------------------------------------------------------------
# Structure
# -----------------------------------------------------------------------------

test_that("accepted expressions give the expected tree and canonical text", {
  for (case in accepted) {
    expect_identical(parse_expr(case$text), case$tree, info = case$text)
    expect_identical(format_expr(parse_expr(case$text)), case$canonical, info = case$text)
  }
})

test_that("redundant brackets don't change the tree; order and nesting of a - chain do", {
  expect_identical(parse_expr("A - B - C"), parse_expr("(A - B) - C"))
  expect_identical(parse_expr("A | B | C"), parse_expr("((A | B) | C)"))
  expect_false(identical(parse_expr("A - (B - C)"), parse_expr("A - B - C")))
  expect_false(identical(parse_expr("B | A"), parse_expr("A | B")))
})

test_that("names are case-sensitive and need not end in .tsv", {
  tree <- parse_expr("a.tsv | A.tsv | A")
  expect_identical(puzzleapp:::combined_expression_operands(tree), c("a.tsv", "A.tsv", "A"))
})

test_that("parse(format(tree)) is identical to the tree for every accepted case", {
  for (case in accepted) {
    tree <- parse_expr(case$text)
    expect_identical(parse_expr(format_expr(tree)), tree, info = case$text)
  }
})

test_that("combined_expression_operands lists each name once, in order of first mention", {
  expect_identical(puzzleapp:::combined_expression_operands(parse_expr("C | (A & (B - A))")), c("C", "A", "B"))
  expect_identical(puzzleapp:::combined_expression_operands(parse_expr("A | A")), "A")
  expect_identical(puzzleapp:::combined_expression_operands(parse_expr("A.tsv")), "A.tsv")
})

# -----------------------------------------------------------------------------
# Refused
# -----------------------------------------------------------------------------

test_that("mixing operators at one bracket level is refused with both readings", {
  expect_refused("A | B - C", "'|' and '-'", "(A | B) - C", "A | (B - C)", "Use one operator per bracket level.")
  expect_refused("A - B | C", "'-' and '|'", "A - (B | C)", "(A - B) | C")
  expect_refused("A & B - C", "'&' and '-'", "(A & B) - C", "A & (B - C)")
  expect_refused("A & B | C", "'&' and '|'", "(A & B) | C", "A & (B | C)")
  expect_refused("A | B & C", "'|' and '&'", "(A | B) & C", "A | (B & C)")
  # inside brackets, the message shows that bracket level
  expect_refused("X & (A | B - C)", "A | B - C could mean", "(A | B) - C", "A | (B - C)")
})

test_that("a longer mix is refused, and both of its readings parse", {
  message <- expect_refused("A | B & C - D", "'|', '&' and '-'")
  readings <- regmatches(message, regexec("could mean, among others, (.*) or (.*)\\. Use", message))[[1]][2:3]
  expect_identical(readings, c("((A | B) & C) - D", "A | (B & (C - D))"))
  for (reading in readings) expect_identical(format_expr(parse_expr(reading)), reading)
})

test_that("unary minus is refused with a hint to write A - B", {
  expect_refused("- A", "no unary minus", "write A - B")
  expect_refused("A | - B", "no unary minus", "write A - B")
})

test_that("'!' is refused: NOT is written A - B", {
  expect_refused("!A", "NOT is written A - B")
  expect_refused("A & !B", "NOT is written A - B")
})

test_that("doubled operators, missing operands and missing operators are refused", {
  expect_refused("A || B", "twice in a row", "single '|'")
  expect_refused("A && B", "twice in a row", "single '&'")
  expect_refused("A | & B", "'|' is followed by '&'")
  expect_refused("A B", "No operator between 'A' and 'B'", "| (union), & (intersection) or - (A but not B)")
  expect_refused("A |", "ends with '|'")
  expect_refused("| A", "starts with '|'")
  expect_refused("A + B", "'+' is not an operator")
})

test_that("bracket errors are refused", {
  expect_refused("()", "'()' is empty")
  expect_refused("(A", "'(' is not closed")
  expect_refused("A)", "')' has no matching '('")
  expect_refused("(A |)", "'|' is followed by ')'")
})

test_that("an empty expression is refused", {
  for (text in list("", "   ", "\t\n", NA_character_)) {
    expect_refused(text, "The expression is empty")
  }
  expect_refused(c("A", "B"), "one line of text")
  expect_refused(1, "one line of text")
})

test_that("a name with a character outside the name rule names that character and gives the rule", {
  rule <- puzzleapp:::FILTER_NAME_RULE
  expect_refused("A/B.tsv", "'A/B.tsv' is not a valid filter name", "'/' is not allowed", rule)
  expect_refused("A,B", "'A,B' is not a valid filter name", "',' is not allowed", rule)
  expect_refused("\u00fc.tsv", "'\u00fc' (U+00FC) is not allowed", rule)
  expect_refused("A\u00a0B", "(U+00A0) is not allowed", rule)
  # names are checked before the syntax
  expect_refused("A B/C", "'/' is not allowed")
})

test_that("a name starting with '.' or '_' is refused with the rule", {
  rule <- puzzleapp:::FILTER_NAME_RULE
  expect_refused(".A.tsv", "it starts with '.'", rule)
  expect_refused("_A.tsv", "it starts with '_'", rule)
  expect_refused("A | .B", "'.B' is not a valid filter name")
})

# -----------------------------------------------------------------------------
# Evaluator
# -----------------------------------------------------------------------------

test_that("the evaluator gives base union / intersect / setdiff answers", {
  sets <- list(A = c(1L, 2L, 3L, 4L, 4L), B = c(3L, 4L, 5L), C = c(2L, 5L, 6L))
  eval_text <- function(text) puzzleapp:::eval_combined_expression(parse_expr(text), sets)
  expect_setequal(eval_text("A | B"), union(sets$A, sets$B))
  expect_setequal(eval_text("A & B"), intersect(sets$A, sets$B))
  expect_setequal(eval_text("A - B"), setdiff(sets$A, sets$B))
  expect_setequal(eval_text("(A | B) - C"), setdiff(union(sets$A, sets$B), sets$C))
  expect_setequal(eval_text("(A & B) | C"), union(intersect(sets$A, sets$B), sets$C))
  expect_setequal(eval_text("A - B - C"), setdiff(setdiff(sets$A, sets$B), sets$C))
  expect_setequal(eval_text("A - (B - C)"), setdiff(sets$A, setdiff(sets$B, sets$C)))
  # each id once, even when an operand's vector repeats it
  expect_identical(sort(eval_text("A")), 1:4)
  expect_identical(eval_text("A - A"), integer(0))
})

test_that("the evaluator stops when the tree names an operand missing from sets", {
  sets <- list(A = 1:3)
  expect_error(puzzleapp:::eval_combined_expression(parse_expr("A | B.tsv"), sets), "No result for B.tsv")
})

# -----------------------------------------------------------------------------
# Randomised: round trip and an independent oracle
# -----------------------------------------------------------------------------

# A random tree in canonical form (no same-operator child under | or &, no "-"
# chain as the first operand of "-"), so the parser gives it back unchanged.
random_tree <- function(names, depth, parent = NA, position = 0) {
  if (depth == 0 || (!is.na(parent) && runif(1) < 0.3)) return(leaf(sample(names, 1)))
  ops <- c("|", "&", "-")
  if (parent %in% c("|", "&")) ops <- setdiff(ops, parent)
  if (identical(parent, "-") && position == 1) ops <- setdiff(ops, "-")
  op <- sample(ops, 1)
  list(op = op, args = lapply(seq_len(sample(2:3, 1)), function(k) random_tree(names, depth - 1, op, k)))
}

# The tree as an R logical expression over membership vectors: | , & and & !.
oracle_call <- function(tree) {
  if (is.null(tree$op)) return(as.name(tree$name))
  args <- lapply(tree$args, oracle_call)
  combine <- switch(tree$op,
                    "|" = function(a, b) call("|", a, b),
                    "&" = function(a, b) call("&", a, b),
                    "-" = function(a, b) call("&", a, call("!", b)))
  Reduce(combine, args)
}

test_that("random trees round-trip and evaluate like the logical oracle", {
  set.seed(20261223)
  names <- c("A.tsv", "b_2.tsv", "3c", "D.x.tsv")
  universe <- 1:30
  for (k in 1:50) {
    tree <- random_tree(names, depth = 3)
    text <- format_expr(tree)
    expect_identical(parse_expr(text), tree, info = text)

    sets <- setNames(lapply(names, function(n) sample(universe, sample(0:20, 1))), names)
    membership <- lapply(sets, function(s) universe %in% s)
    expected <- universe[eval(oracle_call(tree), membership)]
    got <- puzzleapp:::eval_combined_expression(tree, sets)
    expect_setequal(got, expected)
    expect_false(anyDuplicated(got) > 0, info = text)
    operands <- puzzleapp:::combined_expression_operands(tree)
    expect_true(all(got %in% unlist(sets[operands])), info = text)
  }
})
