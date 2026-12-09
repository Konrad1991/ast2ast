# Coloured forward-AD Jacobian, compile time part (steps 1-3).
# See development/Plans/coloured_forward_ad.md. Ported from the prototype in
# development/colouring.R; the runtime sweeps are etr::jacobian(f, x, Colouring).

union_deps <- function(a, b) {
  if (anyNA(a) || anyNA(b)) return(NA_integer_)
  sort(union(a, b))
}

is_subset <- function(node) {
  inherits(node, "binary_node") && node$operator %in% c("[", "[[", "at")
}

is_var <- function(node, name) {
  inherits(node, "variable_node") && node$name == name
}

# traverse_ast but action returning TRUE also skips children of binary/function nodes
traverse_colouring <- function(node, action, ...) {
  if (inherits(node, "variable_node")) {
    action(node, ...)
  } else if (inherits(node, "pre_type_node")) {
    action(node, ...)
  } else if (inherits(node, "new_type_node")) {
    action(node, ...)
  } else if (inherits(node, "binary_node")) {
    handled <- isTRUE(action(node, ...))
    if (!handled) {
      traverse_colouring(node$left_node, action, ...)
      traverse_colouring(node$right_node, action, ...)
    }
  } else if (inherits(node, "unary_node")) {
    action(node, ...)
    traverse_colouring(node$obj, action, ...)
  } else if (inherits(node, "if_node")) {
    action(node, ...)
    traverse_colouring(node$condition, action, ...)
    traverse_colouring(node$true_node, action, ...)
    if (!is.null(node$false_node)) {
      traverse_colouring(node$false_node, action, ...)
    }
    if(!is.null(node$else_if_nodes)) {
      lapply(node$else_if_nodes, function(arg) { traverse_colouring(arg, action, ...) })
    }
  } else if (inherits(node, "block_node")) {
    action(node, ...)
    lapply(node$block, function(stmt) traverse_colouring(stmt, action, ...))
  } else if (inherits(node, "nullary_node")) {
    action(node, ...)
  } else if (inherits(node, "for_node")) {
    handled <- isTRUE(action(node, ...))
    traverse_colouring(node$i, action, ...)
    traverse_colouring(node$seq, action, ...)
    if (!handled) traverse_colouring(node$block, action, ...)
  } else if (inherits(node, "while_node")) {
    handled <- isTRUE(action(node, ...))
    traverse_colouring(node$condition, action, ...)
    if (!handled) traverse_colouring(node$block, action, ...)
  } else if (inherits(node, "repeat_node")) {
    handled <- isTRUE(action(node, ...))
    if (!handled) traverse_colouring(node$block, action, ...)
  } else if (inherits(node, "function_node")) {
    handled <- isTRUE(action(node, ...))
    if (!handled) lapply(node$args, function(arg) traverse_colouring(arg, action, ...))
  } else if (inherits(node, "fn_node")) {
    action(node, ...)
  } else if (inherits(node, "literal_node")) {
    action(node, ...)
  } else {
    stop("Unknown node type: ", class(node), call. = FALSE)
  }
}

action_deps <- function(node, acc, symbols, state, target) {
  if (is_subset(node) && is_var(node$left_node, state)) {
    if (inherits(node$right_node, "literal_node")) {
      acc$cols <- c(acc$cols, lit_int(node$right_node))
    } else {
      acc$na <- TRUE
    }
    return(TRUE)
  }
  # ydot[[j]]: reference, resolved in apply_entries against the rows at that point
  if (is_subset(node) && is_var(node$left_node, target)) {
    if (inherits(node$right_node, "literal_node")) {
      acc$refs <- c(acc$refs, lit_int(node$right_node))
    } else {
      acc$na <- TRUE
    }
    return(TRUE)
  }
  # s$a: only the struct side counts (s may be built from the state); the
  # field name is skipped so it cannot collide with an intermediate
  if (inherits(node, "binary_node") && node$operator == "$") {
    traverse_colouring(node$left_node, action_deps, acc, symbols, state, target)
    return(TRUE)
  }
  # matrix indexing of state/target not resolved
  if (inherits(node, "function_node") && node$operator %in% c("[", "[[", "at") &&
      (is_var(node$args[[1]], state) || is_var(node$args[[1]], target))) {
    acc$na <- TRUE
    return(TRUE)
  }
  if (inherits(node, "variable_node")) {
    if (node$name == state || node$name == target) {
      acc$na <- TRUE
    } else if (!is.null(symbols[[node$name]])) {
      d <- union_deps(acc$cols, symbols[[node$name]])
      if (anyNA(d)) acc$na <- TRUE else acc$cols <- d
    }
  }
  FALSE
}

deps <- function(node, symbols, state, target) {
  acc <- new.env(parent = emptyenv())
  acc$cols <- integer(0)
  acc$refs <- integer(0)
  acc$na <- FALSE
  traverse_colouring(node, action_deps, acc, symbols, state, target)
  cols <- if (acc$na) NA_integer_ else sort(unique(acc$cols))
  list(cols = cols, refs = unique(acc$refs))
}

# deparse gives "1L" for integer literals
lit_int <- function(node) as.integer(sub("L$", "", node$name))

is_assign <- function(node) {
  inherits(node, "binary_node") && node$operator %in% c("<-", "=")
}

# coeff * var + offset, or NULL
affine_in <- function(node, var) {
  if (inherits(node, "literal_node")) return(c(0, lit_int(node)))
  if (is_var(node, var)) return(c(1, 0))
  if (inherits(node, "unary_node") && node$operator == "(") return(affine_in(node$obj, var))
  if (inherits(node, "unary_node") && node$operator == "-") {
    a <- affine_in(node$obj, var)
    if (is.null(a)) return(NULL)
    return(-a)
  }
  if (!(inherits(node, "binary_node") && node$operator %in% c("+", "-", "*"))) return(NULL)
  l <- affine_in(node$left_node, var)
  r <- affine_in(node$right_node, var)
  if (is.null(l) || is.null(r)) return(NULL)
  if (node$operator == "+") return(l + r)
  if (node$operator == "-") return(l - r)
  # var * var not affine
  if (l[1] != 0 && r[1] != 0) return(NULL)
  c(l[1] * r[2] + r[1] * l[2], l[2] * r[2])
}

# length(state) or a variable assigned length(state)
is_len <- function(node, state, lens) {
  # name is a symbol; %in% needs character
  if (inherits(node, "variable_node")) return(as.character(node$name) %in% lens)
  inherits(node, "unary_node") && node$operator %in% c("length", "etr::length") &&
    is_var(node$obj, state)
}

# only literals and the state length n; anything else (e.g. input args) -> NULL
bound_fn <- function(node, state, lens) {
  if (inherits(node, "literal_node")) {
    v <- lit_int(node)
    return(function(n) v)
  }
  if (is_len(node, state, lens)) return(function(n) n)
  if (inherits(node, "unary_node") && node$operator == "(") return(bound_fn(node$obj, state, lens))
  if (inherits(node, "unary_node") && node$operator == "-") {
    b <- bound_fn(node$obj, state, lens)
    if (is.null(b)) return(NULL)
    return(function(n) -b(n))
  }
  if (!(inherits(node, "binary_node") && node$operator %in% c("+", "-"))) return(NULL)
  l <- bound_fn(node$left_node, state, lens)
  r <- bound_fn(node$right_node, state, lens)
  if (is.null(l) || is.null(r)) return(NULL)
  if (node$operator == "+") function(n) l(n) + r(n) else function(n) l(n) - r(n)
}

seq_bounds <- function(seq, state, lens) {
  if (inherits(seq, "unary_node") && seq$operator %in% c("seq_along", "etr::seq_along")) {
    if (!is_var(seq$obj, state)) return(NULL)
    return(list(lo = function(n) 1, hi = function(n) n))
  }
  if (inherits(seq, "unary_node") && seq$operator %in% c("seq_len", "etr::seq_len")) {
    hi <- bound_fn(seq$obj, state, lens)
    if (is.null(hi)) return(NULL)
    return(list(lo = function(n) 1, hi = hi))
  }
  if (inherits(seq, "binary_node") && seq$operator == ":") {
    lo <- bound_fn(seq$left_node, state, lens)
    hi <- bound_fn(seq$right_node, state, lens)
    if (is.null(lo) || is.null(hi)) return(NULL)
    # a:b counts down if a > b
    return(list(lo = lo, hi = hi, colon = TRUE))
  }
  NULL
}

# loop twin of action_deps: offsets k of y[[var + k]], fixed cols from outer symbols
action_stencil <- function(node, acc, var, symbols, loc, state, target) {
  if (is_subset(node) && is_var(node$left_node, state)) {
    a <- affine_in(node$right_node, var)
    if (is.null(a)) {
      acc$na <- TRUE
    } else if (a[1] == 1) {
      acc$offsets <- c(acc$offsets, a[2])
    } else if (a[1] == 0) {
      acc$cols <- c(acc$cols, a[2])
    } else {
      acc$na <- TRUE
    }
    return(TRUE)
  }
  # ydot[[var + k]] -> row offset k, ydot[[j]] -> fixed ref j
  if (is_subset(node) && is_var(node$left_node, target)) {
    a <- affine_in(node$right_node, var)
    if (is.null(a)) {
      acc$na <- TRUE
    } else if (a[1] == 1) {
      acc$row_offsets <- c(acc$row_offsets, a[2])
    } else if (a[1] == 0) {
      acc$refs <- c(acc$refs, a[2])
    } else {
      acc$na <- TRUE
    }
    return(TRUE)
  }
  if (inherits(node, "binary_node") && node$operator == "$") {
    traverse_colouring(node$left_node, action_stencil, acc, var, symbols, loc, state, target)
    return(TRUE)
  }
  if (inherits(node, "function_node") && node$operator %in% c("[", "[[", "at") &&
      (is_var(node$args[[1]], state) || is_var(node$args[[1]], target))) {
    acc$na <- TRUE
    return(TRUE)
  }
  if (inherits(node, "variable_node")) {
    if (node$name == state || node$name == target) {
      acc$na <- TRUE
    } else if (!is.null(loc[[node$name]])) {
      s <- loc[[node$name]]
      if (s$na) acc$na <- TRUE
      acc$offsets <- c(acc$offsets, s$offsets)
      acc$cols <- c(acc$cols, s$cols)
    } else if (!is.null(symbols[[node$name]])) {
      if (anyNA(symbols[[node$name]])) acc$na <- TRUE
      acc$cols <- c(acc$cols, symbols[[node$name]])
    }
  }
  FALSE
}

stencil <- function(node, var, symbols, loc, state, target) {
  acc <- new.env(parent = emptyenv())
  acc$offsets <- integer(0)
  acc$cols <- integer(0)
  acc$row_offsets <- integer(0)
  acc$refs <- integer(0)
  acc$na <- FALSE
  traverse_colouring(node, action_stencil, acc, var, symbols, loc, state, target)
  list(
    offsets = unique(acc$offsets), cols = unique(acc$cols),
    row_offsets = unique(acc$row_offsets), refs = unique(acc$refs), na = acc$na
  )
}

# NULL -> dense
for_bands <- function(stmt, symbols, lens, state, target) {
  sb <- seq_bounds(stmt$seq, state, lens)
  if (is.null(sb)) return(NULL)
  var <- stmt$i$name
  body <- if (inherits(stmt$block, "block_node")) stmt$block$block else list(stmt$block)
  loc <- list()
  bands <- list()
  for (s in body) {
    if (!is_assign(s)) return(NULL)
    lhs <- s$left_node
    st <- stencil(s$right_node, var, symbols, loc, state, target)
    if (inherits(lhs, "variable_node")) {
      # bounds were resolved with the old value
      if (as.character(lhs$name) %in% lens) return(NULL)
      # ydot refs in intermediates would need a snapshot of the rows
      if (length(st$row_offsets) > 0 || length(st$refs) > 0) st$na <- TRUE
      loc[[lhs$name]] <- st
    } else if (is_subset(lhs) && is_var(lhs$left_node, target) &&
               identical(affine_in(lhs$right_node, var), c(1, 0))) {
      bands[[length(bands) + 1]] <- st
    } else {
      return(NULL)
    }
  }
  # one entry per loop: bands applied per iteration, as at runtime
  list(list(type = "loop", lo = sb$lo, hi = sb$hi, colon = isTRUE(sb$colon), bands = bands))
}

# ctx: env with symbols, lens, entries; FALSE -> dense
# entries kept in source order: later writes overwrite earlier rows
walk_stmts <- function(stmts, ctx, state, target) {
  for (stmt in stmts) {
    if (inherits(stmt, "for_node")) {
      bands <- for_bands(stmt, ctx$symbols, ctx$lens, state, target)
      if (is.null(bands)) return(FALSE)
      ctx$entries <- c(ctx$entries, bands)
      next
    }
    if (inherits(stmt, "if_node")) {
      if (!walk_if(stmt, ctx, state, target)) return(FALSE)
      next
    }
    if (!is_assign(stmt)) return(FALSE)
    lhs <- stmt$left_node
    d <- deps(stmt$right_node, ctx$symbols, state, target)
    if (inherits(lhs, "variable_node")) {
      # ydot refs in intermediates would need a snapshot of the rows
      ctx$symbols[[lhs$name]] <- if (length(d$refs) > 0) NA_integer_ else d$cols
      if (is_len(stmt$right_node, state, ctx$lens)) {
        ctx$lens <- union(ctx$lens, as.character(lhs$name))
      } else {
        ctx$lens <- setdiff(ctx$lens, as.character(lhs$name))
      }
    } else if (is_subset(lhs) && is_var(lhs$left_node, target) &&
               inherits(lhs$right_node, "literal_node")) {
      ctx$entries[[length(ctx$entries) + 1]] <- list(
        type = "row", i = lit_int(lhs$right_node), cols = d$cols, refs = d$refs
      )
    } else if (is_subset(lhs) && is_var(lhs$left_node, target) &&
               is_len(lhs$right_node, state, ctx$lens) &&
               inherits(lhs$right_node, "variable_node")) {
      # ydot[[n]]: one-row band, stencil relative to n
      v <- lhs$right_node$name
      st <- stencil(stmt$right_node, v, ctx$symbols, list(), state, target)
      b <- bound_fn(lhs$right_node, state, ctx$lens)
      ctx$entries[[length(ctx$entries) + 1]] <- list(type = "loop", lo = b, hi = b, colon = TRUE, bands = list(st))
    } else {
      return(FALSE)
    }
  }
  TRUE
}

# condition ignored: pattern = union over all branches
walk_if <- function(stmt, ctx, state, target) {
  branches <- c(list(stmt$true_node), lapply(stmt$else_if_nodes, function(e) e$true_node))
  # no else: skipping all branches is a path too
  branches <- c(branches, list(stmt$false_node))
  results <- lapply(branches, function(b) {
    bctx <- new.env(parent = emptyenv())
    bctx$symbols <- ctx$symbols
    bctx$lens <- ctx$lens
    bctx$entries <- list()
    stmts <- if (is.null(b)) list() else b$block
    if (!walk_stmts(stmts, bctx, state, target)) return(NULL)
    bctx
  })
  if (any(vapply(results, is.null, logical(1)))) return(FALSE)
  nms <- unique(unlist(lapply(results, function(r) names(r$symbols))))
  for (nm in nms) {
    ds <- lapply(results, function(r) if (is.null(r$symbols[[nm]])) integer(0) else r$symbols[[nm]])
    ctx$symbols[[nm]] <- Reduce(union_deps, ds)
  }
  # length alias only if it holds on every path
  ctx$lens <- Reduce(intersect, lapply(results, function(r) r$lens))
  ctx$entries[[length(ctx$entries) + 1]] <- list(
    type = "if", branches = lapply(results, function(r) r$entries)
  )
  TRUE
}

row_deps <- function(ast, state, target) {
  ctx <- new.env(parent = emptyenv())
  ctx$symbols <- list()
  ctx$lens <- character(0)
  ctx$entries <- list()
  if (!walk_stmts(ast$block, ctx, state, target)) return(list(dense = TRUE))
  list(entries = ctx$entries, symbols = ctx$symbols, dense = FALSE)
}

# union of the current rows js; unwritten or out of range -> NA
resolve_refs <- function(rows, js, n) {
  out <- integer(0)
  for (j in js) {
    if (j < 1 || j > n || is.null(rows[[j]])) return(NA_integer_)
    out <- union_deps(out, rows[[j]])
  }
  out
}

apply_entries <- function(rows, entries, n) {
  for (e in entries) {
    if (e$type == "row") {
      if (e$i >= 1 && e$i <= n) {
        rows[e$i] <- list(union_deps(e$cols, resolve_refs(rows, e$refs, n)))
      }
    } else if (e$type == "if") {
      outs <- lapply(e$branches, function(b) apply_entries(rows, b, n))
      for (i in seq_len(n)) {
        rs <- lapply(outs, function(o) o[[i]])
        rs <- rs[!vapply(rs, is.null, logical(1))]
        if (length(rs) > 0) rows[i] <- list(Reduce(union_deps, rs))
      }
    } else {
      lo <- e$lo(n)
      hi <- e$hi(n)
      idx <- if (e$colon) lo:hi else if (hi >= lo) lo:hi else integer(0)
      # out-of-range iteration: runtime error / unknown write -> dense
      if (any(idx < 1 | idx > n)) {
        rows[] <- list(NA_integer_)
        next
      }
      for (i in idx) {
        for (b in e$bands) {
          if (b$na) {
            rows[i] <- list(NA_integer_)
            next
          }
          cols <- unique(c(i + b$offsets, b$cols))
          cols <- as.integer(cols[cols >= 1 & cols <= n])
          rows[i] <- list(union_deps(cols, resolve_refs(rows, c(b$refs, i + b$row_offsets), n)))
        }
      }
    }
  }
  rows
}

# NULL -> dense J
materialize <- function(rd, n) {
  if (rd$dense) return(NULL)
  rows <- apply_entries(vector("list", n), rd$entries, n)
  # unfilled row -> dense, never a wrong pattern
  if (any(vapply(rows, is.null, logical(1)))) return(NULL)
  if (any(vapply(rows, anyNA, logical(1)))) return(NULL)
  rows
}

# greedy, natural column order; NULL -> dense J
color_columns <- function(rows, n) {
  if (is.null(rows)) return(NULL)
  conflict <- vector("list", n)
  for (r in rows) {
    for (j in r) conflict[[j]] <- union(conflict[[j]], setdiff(r, j))
  }
  color <- integer(n)
  for (j in seq_len(n)) {
    used <- color[conflict[[j]]]
    k <- 1L
    while (k %in% used) k <- k + 1L
    color[j] <- k
  }
  color
}

# rows "runtime" would take by reverse sweeps: same greedy rule as
# choose_dense_rows in Derivatives.hpp. Returns list(k, sweeps)
dense_row_split <- function(rows, n) {
  ncolours <- function(r) {
    used <- unique(unlist(r))
    if (length(used) == 0L) 0L else max(color_columns(r, n)[used])
  }
  nnz <- lengths(rows)
  ord <- order(nnz, decreasing = TRUE)
  best <- ncolours(rows)
  best_k <- 0L
  rest <- rows
  k <- 1L
  while (k <= length(rows) && k < best) {
    rest[ord[k]] <- list(integer(0))
    left <- if (k < length(rows)) nnz[ord[k + 1L]] else 0L
    if (k + left < best) {
      cost <- k + ncolours(rest)
      if (cost < best) {
        best <- cost
        best_k <- k
      }
    }
    k <- k + 1L
  }
  list(k = best_k, sweeps = best)
}

# --- jacobian(f, x, colouring = "static", n = <literal>) ------------------

is_return_of <- function(node) {
  inherits(node, "unary_node") && node$operator == "return"
}

is_alloc_call <- function(node) {
  inherits(node, c("unary_node", "binary_node", "function_node")) &&
    sub("^etr::", "", node$operator) %in% c("numeric", "double", "vector", "rep")
}

# a whole assignment to the returned variable is only safe as its allocation,
# top level, before any other use; a later one (out <- out + sum(y)) would
# hide dependencies
target_assignments_ok <- function(stmts, target) {
  env <- new.env(parent = emptyenv())
  env$whole <- 0L
  env$seen <- FALSE
  env$ok <- TRUE
  for (stmt in stmts) {
    if (is_assign(stmt) && is_var(stmt$left_node, target)) {
      env$whole <- env$whole + 1L
      if (env$seen || !is_alloc_call(stmt$right_node)) env$ok <- FALSE
      env$seen <- TRUE
      next
    }
    traverse_colouring(stmt, function(node, ...) {
      if (is_var(node, target)) env$seen <- TRUE
      if (is_assign(node) && is_var(node$left_node, target)) env$ok <- FALSE
      FALSE
    })
  }
  env$ok && env$whole <= 1L
}

# pattern + colours of f's Jacobian for length(x) == n, worked out at
# translation time. Returns list(rows, color, m) or a string: why it falls
# back to the plain jacobian (one sweep per column).
colouring_of_fn <- function(fn, n, function_registry) {
  state <- fn$args_f[[1L]]$get_name()
  env <- new.env(parent = emptyenv())
  env$r_fct <- FALSE
  env$real_type <- "etr::Double"
  ast <- tryCatch(parse_body(fn$AST, env, function_registry), error = function(e) NULL)
  if (is.null(ast) || length(ast$block) == 0L) return("the body of f could not be analysed")
  stmts <- ast$block
  last <- stmts[[length(stmts)]]
  ret <- if (is_return_of(last)) last$obj else last
  body <- list(block = stmts[-length(stmts)])
  if (inherits(ret, "variable_node")) {
    target <- as.character(ret$name)
    if (!target_assignments_ok(body$block, target)) {
      return(sprintf("%s is assigned as a whole after its allocation", target))
    }
    rows <- materialize(row_deps(body, state, target), n)
    m <- n
  } else if (inherits(ret, "function_node") && sub("^etr::", "", ret$operator) == "c") {
    rd <- row_deps(body, state, ".no_target")
    if (rd$dense) return("the statements before return(c(...)) could not be analysed")
    rows <- lapply(ret$args, function(a) deps(a, rd$symbols, state, ".no_target")$cols)
    if (any(vapply(rows, anyNA, logical(1)))) rows <- NULL
    m <- length(rows)
  } else {
    return("f has to return a variable filled element-wise or c(...)")
  }
  if (is.null(rows)) return("the sparsity pattern could not be resolved")
  if (any(vapply(rows, function(r) any(r > n), logical(1)))) {
    return("f reads x beyond n")
  }
  list(rows = rows, color = color_columns(rows, n), m = m)
}

# C++ etr::Colouring: per column its colour and the rows it touches (CSC, 0-based)
colouring_cpp <- function(col, n) {
  col_rows <- vector("list", n)
  for (i in seq_along(col$rows)) {
    for (j in col$rows[[i]]) col_rows[[j]] <- c(col_rows[[j]], i)
  }
  col_ptr <- c(0L, cumsum(lengths(col_rows)))
  row_idx <- as.integer(unlist(col_rows)) - 1L
  ints <- function(v) paste(v, collapse = ", ")
  sprintf(
    "etr::Colouring{%dUL, %dUL, %dUL, std::vector<int>{%s}, std::vector<int>{%s}, std::vector<int>{%s}}",
    as.integer(n), as.integer(col$m), as.integer(max(c(0L, col$color))),
    ints(col$color - 1L), ints(col_ptr), ints(row_idx)
  )
}

# Takes colouring = / n = off jacobian's args (in place, they never reach C++).
# Returns list(colouring, n) or an error string. Errors are returned before
# the args are taken off: infer runs more than once, every pass has to fail.
jacobian_colouring_args <- function(node, real_type, vars_list) {
  nms <- names(node$args)
  if (is.null(nms)) nms <- rep("", length(node$args))
  bad <- setdiff(nms[nzchar(nms)], c("colouring", "n"))
  if (length(bad) > 0) return(sprintf("jacobian: unknown argument %s", bad[[1L]]))
  arg_of <- function(nm) {
    idx <- which(nms == nm)
    if (length(idx) == 0L) NULL else node$args[[idx]]
  }
  col <- arg_of("colouring")
  nn <- arg_of("n")
  res <- list(colouring = "none", n = NULL)
  if (!is.null(col)) {
    mode <- if (inherits(col, "literal_node") && col$literal_type == "character") {
      remove_double_quotes(col$name)
    } else ""
    if (!(mode %in% c("static", "runtime"))) {
      return("jacobian: colouring has to be \"static\" or \"runtime\"")
    }
    res$colouring <- mode
  }
  if (!is.null(nn)) {
    if (!inherits(nn, "literal_node") || !grepl("^[0-9]+L?$", nn$name) || lit_int(nn) < 1L) {
      return("jacobian: n has to be a positive integer literal, e.g. n = 100L")
    }
    res$n <- lit_int(nn)
  }
  if (res$colouring == "static" && is.null(res$n)) {
    return("jacobian: colouring = \"static\" needs the length of x as a literal, e.g. n = 100L")
  }
  if (res$colouring != "static" && !is.null(res$n)) {
    return("jacobian: n is only used with colouring = \"static\"")
  }
  if (res$colouring != "none" && real_type == "etr::ReverseDouble") {
    return(sprintf("jacobian: colouring = \"%s\" requires translate(derivative = \"forward\") or no derivative", res$colouring))
  }
  if (res$colouring == "runtime") {
    err <- check_runtime_colouring(node$args[[1L]], vars_list)
    if (!is.null(err)) return(err)
  }
  if (any(nzchar(nms))) node$args <- node$args[!nzchar(nms)]
  res
}

# --- jacobian(f, x, colouring = "runtime") ---------------------------------
# f is a functor (development/Plans/scalar_type_parameter.md): the tape pass
# instantiates it with ReverseDouble, the sweeps with ETR_REAL.

runtime_colouring_fn <- function(f_arg, vars_list) {
  if (!inherits(f_arg, "variable_node")) return(NULL)
  name <- if (is.symbol(f_arg$name)) deparse(f_arg$name) else f_arg$name
  fn <- vars_list[[name]]
  if (!inherits(fn, "fn_node") || is.null(fn$cpp_path)) return(NULL)
  fn
}

check_runtime_colouring <- function(f_arg, vars_list) {
  fn <- runtime_colouring_fn(f_arg, vars_list)
  if (is.null(fn)) {
    return("jacobian: colouring = \"runtime\" needs f as a named fn (f <- fn(...)), not an inline fn")
  }
  runtime_colouring_reverse_error(fn, vars_list)
}

# f is checked with one scalar type, but also instantiated with others
# (ReverseDouble for the runtime pattern, Dual in a plain double translation)
ad_only_fcts <- c("seed", "unseed", "get_dot", "deriv")

# NOTE: lbfgsb clears the tape and returns plain doubles: inside a function
# that is differentiated (nuts, gradient, hessian, ...) the gradient would be
# silently wrong. Remove once lbfgsb is differentiable (implicit function theorem).
not_differentiable_fcts <- c("lbfgsb")

ode_solvers <- c("cvode", "ida")

has_borrow_args <- function(fn) {
  any(vapply(fn$args_f, function(a) {
    inherits(a, "pre_type_node") && startsWith(a$get_data_struct_verbose(), "borrow")
  }, logical(1L)))
}

# reverse mode: fns with borrow args only as rhs / res / jac of cvode or ida
# (the solver builds the Borrow<ReverseDouble> views itself)
reverse_borrow_error <- function(node, vars_list) {
  borrow_fn <- function(name) {
    fn <- if (nzchar(name)) vars_list[[name]] else NULL
    inherits(fn, "fn_node") && has_borrow_args(fn)
  }
  if (borrow_fn(node$operator)) {
    return(sprintf(
      "%s has borrow arguments: in reverse mode such a function can only be passed to cvode or ida, not called",
      node$operator
    ))
  }
  if (node$operator %in% ode_solvers) return(NULL)
  args <- if (inherits(node, "unary_node")) {
    list(node$obj)
  } else if (inherits(node, "binary_node")) {
    list(node$left_node, node$right_node)
  } else if (inherits(node, "function_node")) {
    node$args
  } else {
    list()
  }
  for (a in args) {
    if (!inherits(a, "variable_node")) next
    name <- if (is.symbol(a$name)) deparse(a$name) else a$name
    if (borrow_fn(name)) {
      return(sprintf(
        "%s has borrow arguments: in reverse mode such a function can only be passed to cvode or ida, not to %s",
        name, node$operator
      ))
    }
  }
  NULL
}
borrow_fcts <- c("borrow_vec", "borrow_vector", "borrow_mat", "borrow_matrix", "borrow_array")

# NOTE: R code, not nodes: inner fns are transpiled only after this check
runtime_colouring_reverse_error <- function(fn, vars_list, context = "jacobian: colouring = \"runtime\"",
                                            forbidden = ad_only_fcts) {
  visited <- character()
  cvode_args <- character()
  collect_cvode_args <- function(code) {
    if (!is.call(code)) return(invisible())
    if (is.symbol(code[[1L]]) && as.character(code[[1L]]) %in% ode_solvers) {
      for (el in as.list(code)[-1L]) {
        if (is.symbol(el)) cvode_args <<- c(cvode_args, as.character(el))
      }
    }
    for (el in as.list(code)) collect_cvode_args(el)
  }
  # borrow args only for fns passed to cvode / ida (the solver builds the views itself)
  walk <- function(code, allow_borrow = FALSE) {
    if (is.symbol(code)) {
      name <- as.character(code)
      used <- if (nzchar(name)) vars_list[[name]] else NULL
      if (inherits(used, "fn_node") && !is.null(used$cpp_path)) return(visit(used, allow_borrow))
      return(NULL)
    }
    if (!is.call(code)) return(NULL)
    head <- if (is.symbol(code[[1L]])) as.character(code[[1L]]) else ""
    if (head %in% forbidden) {
      return(sprintf("%s cannot be used when f (or a fn it uses) calls %s", context, head))
    }
    if (head %in% borrow_fcts && !allow_borrow) {
      return(sprintf("%s cannot be used when f (or a fn it uses) has borrow arguments", context))
    }
    # rhs <- function(...) defined inline and passed to cvode / ida
    if (head %in% c("<-", "=") && length(code) == 3L && is.symbol(code[[2L]]) &&
        as.character(code[[2L]]) %in% cvode_args) {
      return(walk(code[[3L]], TRUE))
    }
    for (el in as.list(code)) {
      err <- walk(el, allow_borrow || head %in% ode_solvers)
      if (!is.null(err)) return(err)
    }
    NULL
  }
  visit <- function(fn, allow_borrow = FALSE) {
    key <- paste(fn$cpp_path, allow_borrow)
    if (key %in% visited) return(NULL)
    visited <<- c(visited, key)
    collect_cvode_args(fn$raw_body)
    err <- walk(fn$args_f_raw, allow_borrow)
    if (!is.null(err)) return(err)
    walk(fn$raw_body)
  }
  visit(fn)
}

runtime_colouring_cpp <- function(fn) {
  sprintf("etr::runtime_colouring(%s<%s>{})", fn$cpp_path, dependent_scalar("etr::ReverseDouble"))
}

# literal that stringifies to fixed C++ (the colouring data)
cpp_code_node <- R6::R6Class(
  "cpp_code_node",
  inherit = literal_node,
  public = list(
    r_text = NULL,
    initialize = function(code, r_text) {
      self$name <- code
      self$r_text <- r_text
      self$literal_type <- "cpp"
    },
    # NOTE: real_type is set by action_set_true, i.e. after the current_line()
    # snapshot; before that the R text keeps the (possibly huge) data out of it
    stringify = function(indent = "") {
      paste0(indent, if (is.null(self$real_type)) self$r_text else self$name)
    },
    stringify_error_line = function(indent = "") {
      ""
    }
  )
)
