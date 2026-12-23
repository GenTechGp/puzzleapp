# Combined Filter expressions (FEAT-02): parse, format, list operands, evaluate.
# Headless core, no Shiny: the Combined Filter tab and, later, run_pipeline()
# use it.
#
# An expression combines the results of separate filters, named by file name,
# with set operations only:
#   |  union          &  intersection          -  A but not B (setdiff)
# There is no unary NOT and no "!". Brackets group terms, and each bracket
# level uses one operator, so there is no precedence to remember: A | B | C and
# A - B - C need no brackets (a "-" chain runs left to right: (A - B) - C), but
# A & B | C or A | B - C is refused and the message shows two readings.
#
#   expr    := primary (op primary)*      all ops at one bracket level the same
#   primary := NAME | '(' expr ')'
#
# NAME follows the one filter-name rule (FILTER_NAME_PATTERN, valid_filter_name(),
# R/filter_utility_legacy.R); names are case-sensitive and need not end in
# .tsv. Whitespace is optional; "-" is not a name character, so "A-B" reads
# as "A - B".
#
# Tree: a leaf is list(name = "A.tsv"); a node is list(op = "|", args = list(...)).
# "|" and "&" are n-ary and flattened, and so is a left-nested "-" chain (args
# A, B, C means (A - B) - C). Operands keep the order they were written in.
# Redundant brackets don't change the tree ((A | B) | C, A | (B | C) and
# ((A | B | C)) are one tree), so parse(format(tree)) is identical to tree.

COMBINED_OPERATORS <- c("|", "&", "-")
COMBINED_OPERATORS_HELP <- "| (union), & (intersection) or - (A but not B)"

# Tokens: an operator, a bracket, a "!" (refused with a hint), or a chunk of
# anything else up to the next of these or whitespace. "-" goes last in the
# character class, where it is literal.
COMBINED_SEPARATORS <- paste(c(setdiff(COMBINED_OPERATORS, "-"), "(", ")", "!", "-"), collapse = "")
COMBINED_TOKEN_REGEX <- sprintf("[%s]|[^\\s%s]+", COMBINED_SEPARATORS, COMBINED_SEPARATORS)

combined_expression_error <- function(message) {
  stop(errorCondition(message, class = "combined_expression_error", call = NULL))
}

combined_leaf <- function(node) is.null(node[["op"]])

# A node, with same-operator children spliced in: any argument of "|" and "&"
# (both associative), and only the first argument of "-" ((A - B) - C is the
# chain A - B - C, but A - (B - C) is not).
combined_node <- function(op, args) {
  flat <- list()
  for (i in seq_along(args)) {
    arg <- args[[i]]
    splice <- !combined_leaf(arg) && arg[["op"]] == op && (op != "-" || i == 1)
    flat <- c(flat, if (splice) arg[["args"]] else list(arg))
  }
  list(op = op, args = flat)
}

# One reading of a bracket level that mixes operators, for the message that
# refuses it: items are the level's operands, ops[i] sits between items[[i]]
# and items[[i + 1]], and `order` lists the operators loosest first.
combined_reading <- function(items, ops, order) {
  if (length(items) == 1) return(items[[1]])
  op <- order[order %in% ops][1]
  cut <- which(ops == op)
  starts <- c(1, cut + 1)
  ends <- c(cut, length(items))
  args <- lapply(seq_along(starts), function(k) {
    s <- starts[k]
    e <- ends[k]
    combined_reading(items[s:e], ops[seq_len(e - s) + s - 1], order)
  })
  combined_node(op, args)
}

# An operand of a bracket level as written: a group keeps its brackets.
combined_item_text <- function(item) {
  if (combined_leaf(item)) item[["name"]] else paste0("(", format_combined_expression(item), ")")
}

# "'a'", "'a' and 'b'", "'a', 'b' and 'c'"
combined_quote_list <- function(x) {
  x <- sprintf("'%s'", x)
  n <- length(x)
  if (n == 1) x else paste(paste(x[-n], collapse = ", "), "and", x[n])
}

# Split text into tokens (COMBINED_TOKEN_REGEX); whitespace separates and is
# dropped. Every chunk that isn't an operator or a bracket must follow the
# filter-name rule; a message names the chunk and, where one character is the
# problem, that character.
combined_tokens <- function(text) {
  tokens <- regmatches(text, gregexpr(COMBINED_TOKEN_REGEX, text, perl = TRUE))[[1]]
  if ("!" %in% tokens) {
    combined_expression_error("'!' is not an operator: there is no NOT. NOT is written A - B (A but not B).")
  }
  for (chunk in tokens[!tokens %in% c(COMBINED_OPERATORS, "(", ")")]) {
    if (valid_filter_name(chunk)) next
    chars <- strsplit(chunk, "")[[1]]
    # A character may be in a name when it may follow a leading letter.
    allowed <- vapply(chars, function(ch) valid_filter_name(paste0("A", ch)), logical(1), USE.NAMES = FALSE)
    if (all(allowed)) {
      combined_expression_error(sprintf("'%s' is not a valid filter name: it starts with '%s'. %s",
                                        chunk, chars[1], FILTER_NAME_RULE))
    }
    if (!any(allowed)) {
      combined_expression_error(sprintf("'%s' is not an operator: join filter names with %s.",
                                        chunk, COMBINED_OPERATORS_HELP))
    }
    bad <- chars[!allowed][1]
    code <- utf8ToInt(bad)
    # a code point tells apart look-alikes such as a non-breaking space
    shown <- if (code < 33 || code > 126) sprintf("'%s' (U+%04X)", bad, code) else sprintf("'%s'", bad)
    combined_expression_error(sprintf("'%s' is not a valid filter name: %s is not allowed. %s Join names with %s.",
                                      chunk, shown, FILTER_NAME_RULE, COMBINED_OPERATORS_HELP))
  }
  tokens
}

# Parse a Combined Filter expression into a tree (see the top of this file).
# Stops with a condition of class "combined_expression_error" (no call) whose
# message says what is wrong and what to write; the Combined Filter tab shows
# it as is. Names are checked before the syntax.
parse_combined_expression <- function(text) {
  if (!is.character(text) || length(text) != 1) {
    combined_expression_error("The expression must be one line of text.")
  }
  if (is.na(text)) text <- ""
  text <- enc2utf8(text)
  if (!validUTF8(text)) combined_expression_error("The expression is not valid UTF-8 text.")
  tokens <- combined_tokens(text)
  if (length(tokens) == 0) {
    combined_expression_error(sprintf("The expression is empty. Write filter names joined by %s, e.g. A.tsv | B.tsv.",
                                      COMBINED_OPERATORS_HELP))
  }

  pos <- 1
  peek <- function() if (pos <= length(tokens)) tokens[pos] else NA_character_
  prev <- function() if (pos > 1) tokens[pos - 1] else NA_character_
  is_name <- function(tok) !is.na(tok) && !tok %in% c(COMBINED_OPERATORS, "(", ")")

  # A name or a bracketed group, where one is required.
  parse_operand <- function(depth) {
    tok <- peek()
    before <- prev()
    if (is_name(tok)) {
      pos <<- pos + 1
      return(list(name = tok))
    }
    if (identical(tok, "(")) {
      pos <<- pos + 1
      return(parse_level(depth + 1))
    }
    if (identical(tok, "-")) {
      combined_expression_error("'-' needs a filter name on its left: there is no unary minus. To keep A but not B, write A - B.")
    }
    if (is.na(tok)) {
      combined_expression_error(sprintf("The expression ends with '%s': write a filter name after it, e.g. %s.",
                                        before, if (before == "(") "(A | B)" else sprintf("A %s B", before)))
    }
    if (tok == ")") {
      if (identical(before, "(")) {
        combined_expression_error("'()' is empty: write a filter name or a term inside the brackets, e.g. (A | B).")
      }
      if (is.na(before)) {
        combined_expression_error("')' has no matching '(': remove it, or add '(' where its group starts.")
      }
      combined_expression_error(sprintf("'%s' is followed by ')': write a filter name after '%s', e.g. (A %s B).",
                                        before, before, before))
    }
    # tok is "|" or "&"
    if (is.na(before)) {
      combined_expression_error(sprintf("The expression starts with '%s': write a filter name before it, e.g. A %s B.",
                                        tok, tok))
    }
    if (before == "(") {
      combined_expression_error(sprintf("'(' is followed by '%s': write a filter name before '%s', e.g. (A %s B).",
                                        tok, tok, tok))
    }
    if (before == tok) {
      combined_expression_error(sprintf("'%s' appears twice in a row: write a single '%s', e.g. A %s B.",
                                        tok, tok, tok))
    }
    combined_expression_error(sprintf("'%s' is followed by '%s' with no filter name between them: write a filter name after '%s'.",
                                      before, tok, before))
  }

  # One bracket level (depth 0 is the whole expression), up to its ")" or the end.
  parse_level <- function(depth) {
    items <- list(parse_operand(depth))
    ops <- character()
    repeat {
      tok <- peek()
      if (is.na(tok)) {
        if (depth > 0) combined_expression_error("A '(' is not closed: add ')' where its group ends.")
        break
      }
      if (tok == ")") {
        if (depth == 0) combined_expression_error("')' has no matching '(': remove it, or add '(' where its group starts.")
        pos <<- pos + 1
        break
      }
      if (!tok %in% COMBINED_OPERATORS) {
        combined_expression_error(sprintf("No operator between '%s' and '%s': join them with %s, e.g. A | B.",
                                          prev(), tok, COMBINED_OPERATORS_HELP))
      }
      pos <<- pos + 1
      ops <- c(ops, tok)
      items <- c(items, list(parse_operand(depth)))
    }
    if (length(ops) == 0) return(items[[1]])
    kinds <- unique(ops)
    if (length(kinds) > 1) {
      as_written <- paste(c(rbind(vapply(items, combined_item_text, ""), c(ops, ""))), collapse = " ")
      # first reading: the operator written first binds first; second: it binds last
      readings <- vapply(list(rev(kinds), kinds), function(order) {
        format_combined_expression(combined_reading(items, ops, order))
      }, "")
      combined_expression_error(sprintf(
        "Brackets are needed where %s meet: %s could mean%s %s or %s. Use one operator per bracket level.",
        combined_quote_list(kinds), trimws(as_written), if (length(kinds) > 2) ", among others," else "",
        readings[1], readings[2]))
    }
    combined_node(kinds, items)
  }

  # parse_level(0) returns only at the end of the text: a ")" there is refused
  parse_level(0)
}

# Canonical text of a Combined Filter tree: single spaces around operators and
# brackets around every term that has an operator (one operator per bracket
# level). Equal trees give equal text; it is used in messages and in the
# provenance hash.
format_combined_expression <- function(tree) {
  if (combined_leaf(tree)) return(tree[["name"]])
  op <- tree[["op"]]
  if (!op %in% COMBINED_OPERATORS) stop(sprintf("Unknown operator '%s' in a Combined Filter tree.", op), call. = FALSE)
  parts <- vapply(tree[["args"]], function(child) {
    text <- format_combined_expression(child)
    if (combined_leaf(child)) text else paste0("(", text, ")")
  }, "")
  paste(parts, collapse = paste0(" ", op, " "))
}

# Operand names of a tree, once each, in order of first mention.
combined_expression_operands <- function(tree) {
  walk <- function(node) {
    if (combined_leaf(node)) node[["name"]] else unlist(lapply(node[["args"]], walk))
  }
  unique(walk(tree))
}

# Ids the expression keeps. sets is a named list of id vectors, one per operand
# name. Built from the operands' sets by union, intersect and setdiff only, so
# every id kept is in some operand's set. Order is unspecified; callers sort.
eval_combined_expression <- function(tree, sets) {
  missing <- setdiff(combined_expression_operands(tree), names(sets))
  if (length(missing) > 0) {
    stop(sprintf("No result for %s in the Combined Filter.", paste(missing, collapse = ", ")), call. = FALSE)
  }
  set_ops <- list("|" = union, "&" = intersect, "-" = setdiff)
  eval_node <- function(node) {
    if (combined_leaf(node)) return(unique(sets[[node[["name"]]]]))
    Reduce(set_ops[[node[["op"]]]], lapply(node[["args"]], eval_node))
  }
  eval_node(tree)
}
