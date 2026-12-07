# =====================================================================
# Create tree
# =====================================================================
create_type_tree <- function(code, env) {
  code <- as.list(code)
  operator <- deparse(code[[1L]])
  n_errors_before <- length(env$errors)
  arity_check(code, env)
  if (length(env$errors) > n_errors_before) {
    stop(env$errors[[length(env$errors)]], call. = FALSE)
  }

  if (operator == "type") {

    if (is.symbol(code[[3L]])) {
      elem <- deparse(code[[3L]])
      custom_type <- env$list[[elem]]
      if (!is.null(custom_type) && inherits(custom_type, "new_type_node")) {
        t <- custom_type$clone()
        t$var_name <- deparse(code[[2L]])
        t$type_decl <- TRUE
        t$fct_input <- env$fct_input
        t$iterator <- FALSE
        t$error <- NULL
        t$r_fct <- env$r_fct
        t$real_type <- env$real_type
        return(t)
      }
    }

    t <- pre_type_node$new(iterator = FALSE, type_decl = TRUE, fct_input = env$fct_input, error = NULL)
    t$name <- deparse(code[[2L]])
    t$r_fct <- env$r_fct
    t$real_type <- env$real_type
    if (is.symbol(code[[3L]])) {
      t$data_struct <- scalar$new()
      t$data_struct$real_type <- env$real_type
      t$data_struct$r_fct <- env$r_fct
      t$data_struct$base_type <- resolve_type_collection(code[[3L]], env)
    } else {
      t$data_struct <- parse_type_tree(code[[3L]], env)
    }
    return(t)
  }

  else if (operator == "scalar") {
    s <- scalar$new()
    s$r_fct <- env$r_fct
    s$real_type <- env$real_type
    s$base_type <- resolve_base_type(code[[2L]], env)
    return(s)
  }
  else if (operator %in% c("vec", "vector")) {
    v <- vec$new()
    v$r_fct <- env$r_fct
    v$real_type <- env$real_type
    v$base_type <- resolve_base_type(code[[2L]], env)
    return(v)
  }
  else if (operator %in% c("mat", "matrix")) {
    m <- mat$new()
    m$r_fct <- env$r_fct
    m$real_type <- env$real_type
    m$base_type <- resolve_base_type(code[[2L]], env)
    return(m)
  }
  else if (operator == "array") {
    a <- arr$new()
    a$r_fct <- env$r_fct
    a$real_type <- env$real_type
    a$base_type <- resolve_base_type(code[[2L]], env)
    return(a)
  }
  else if (operator == "collection") {
    c <- collection$new()
    c$r_fct <- env$r_fct
    c$real_type <- env$real_type
    c$type <- resolve_type_collection(code[[2L]], env)
    if (is_base_type(c$type)) {
      add_error(env, "collections cannot contain basic types but only class types")
    } else {
      c$element_type <- env$list[[c$type]]
    }
    return(c)
  }

  else if (operator %in% names(layout_usages)) {
    kind <- layout_usages[[operator]]
    layout_name <- deparse(code[[2L]])
    def <- env$list[[layout_name]]
    if (!inherits(def, "layout_def") || def$kind != kind) {
      add_error(env, sprintf("%s(%s): %s is not defined with %s()",
                             operator, layout_name, layout_name, layout_constructors[[kind]]))
      u <- unresolved_node$new()
      u$name <- operator
      u$base_type <- NA_character_
      return(u)
    }
    if (startsWith(operator, "named_borrow_") && !env$fct_input) {
      add_error(env, sprintf("borrow types only allowed in function inputs, found %s", operator))
    }
    ds <- switch(operator,
      named_vec = vec$new(), named_borrow_vec = borrow_vec$new(),
      named_mat = mat$new(), named_borrow_mat = borrow_mat$new(),
      named_array = arr$new(), named_borrow_array = borrow_arr$new(),
      named_collection = collection$new()
    )
    if (kind == "collection") {
      ds$type <- def$element_type
      ds$element_type <- env$list[[def$element_type]]
    } else {
      ds$base_type <- def$base_type
    }
    ds$r_fct <- env$r_fct
    ds$real_type <- env$real_type
    ds$layout <- def
    return(ds)
  }

  else if (operator %in% c("borrow_vec", "borrow_vector") && env$fct_input) {
    # inner fns: checked at the use site (reverse_borrow_error)
    if ((env$r_fct && env$real_type %in% c("etr::Dual", "etr::ReverseDouble")) ||
        (!env$inner_fct && !env$r_fct && env$real_type == "etr::ReverseDouble")) {
      add_error(env, "borrow types cannot be used together with automatic differentiation (reverse; forward only when output = \"R\")")
    }
    v <- borrow_vec$new()
    v$base_type <- resolve_base_type(code[[2L]], env)
    v$r_fct <- env$r_fct
    v$real_type <- env$real_type
    return(v)
  }
  else if (operator %in% c("borrow_mat", "borrow_matrix") && env$fct_input) {
    # inner fns: checked at the use site (reverse_borrow_error)
    if ((env$r_fct && env$real_type %in% c("etr::Dual", "etr::ReverseDouble")) ||
        (!env$inner_fct && !env$r_fct && env$real_type == "etr::ReverseDouble")) {
      add_error(env, "borrow types cannot be used together with automatic differentiation (reverse; forward only when output = \"R\")")
    }
    m <- borrow_mat$new()
    m$base_type <- resolve_base_type(code[[2L]], env)
    m$r_fct <- env$r_fct
    m$real_type <- env$real_type
    return(m)
  }
  else if (operator == "borrow_array" && env$fct_input) {
    # inner fns: checked at the use site (reverse_borrow_error)
    if ((env$r_fct && env$real_type %in% c("etr::Dual", "etr::ReverseDouble")) ||
        (!env$inner_fct && !env$r_fct && env$real_type == "etr::ReverseDouble")) {
      add_error(env, "borrow types cannot be used together with automatic differentiation (reverse; forward only when output = \"R\")")
    }
    a <- borrow_arr$new()
    a$base_type <- resolve_base_type(code[[2L]], env)
    a$r_fct <- env$r_fct
    a$real_type <- env$real_type
    return(a)
  }

  else if (operator %in% c("borrow_vec", "borrow_vector", "borrow_mat", "borrow_matrix", "borrow_array")) {
    add_error(env, sprintf("borrow types only allowed in function inputs, found %s", operator))
    u <- unresolved_node$new()
    u$name <- operator
    u$base_type <- resolve_base_type(code[[2L]], env)
    return(u)
  }

  else if (operator == "const" && env$fct_input) {
    t <- parse_type_tree(code[[2L]], env)
    t$const_or_mut <- "const"
    return(t)
  }
  else if (operator == "ref" && env$fct_input && env$r_fct) {
    warning("ref has no effect when the output is an R function, as arguments are passed as SEXP")
    t <- parse_type_tree(code[[2L]], env)
    t$copy_or_ref <- "ref"
    return(t)
  }
  else if (operator == "ref" && env$fct_input) {
    t <- parse_type_tree(code[[2L]], env)
    t$copy_or_ref <- "ref"
    return(t)
  }

  else  {
    bt <- NA_character_
    if (length(code) >= 2L) {
      bt <- resolve_base_type(code[[2L]], env)
    }
    add_error(env, sprintf("Found unsupported data structure: %s", operator))
    u <- unresolved_node$new()
    u$name <- operator
    u$base_type <- bt
    return(u)
  }

}

# =====================================================================
# Parser
# =====================================================================
parse_type_tree <- function(code, env) {
  if (!is.symbol(code) && is.call(code)) {
    return(create_type_tree(code, env))
  }
  add_error(env, sprintf("Found unsupported base type: %s", deparse(code)))
  s <- scalar$new()
  s$base_type <- deparse(code)
  s
}

# layouts are part_of_etr too, but user-defined
is_builtin_type <- function(t) {
  inherits(t, "new_type_node") && isTRUE(t$part_of_etr)
}

parse_new_type <- function(code, env) {
  code <- as.list(code)
  operator <- deparse(code[[1L]])
  if (operator == "new_type") {
    name <- deparse(code[[2L]])
    unallowed <- unallowed_signs(name)
    if (!is.null(unallowed)) {
      add_error(env, paste0(unallowed, " found in ", name))
    } else if (not_cpp_keyword(name)) {
      add_error(env, paste0("Invalid type name: is a C++ keyword --> ", name))
    }
    if (is_builtin_type(env$list[[name]])) {
      add_error(env, paste0("Invalid type name: is a built-in type --> ", name))
    } else if (!is.null(env$list[[name]])) {
      add_error(env, paste0("Duplicated type name: ", name))
    }
    env$new_type <- new_type_node$new(name)
    parse_new_type(code[[3]], env)
  }
  if (operator == "slots") {
    code <- code[-1]
    if (length(code) == 0) {
      add_error(env, "A custom type must have at least one slot")
    }
    env$new_type$slots <- list()
    for (i in seq_len(length(code))) {
      if (is.symbol(code[[i]])) {
        env$new_type$slots[[i]] <- env$list[[deparse(code[[i]])]]
      } else {
        operator <- deparse(code[[i]][[1L]])
        if (operator == "type") {
          env$new_type$slots[[i]] <- parse_type_tree(code[[i]], env)
        } else if (operator == "new_type") {
          env$new_type$slots[[i]] <- parse_type_tree(code[[i]], env)
        } else {
          add_error(env, sprintf("Found unsupported function %s", operator))
        }
        if (operator %in% c("type", "new_type")) {
          slot_name <- env$new_type$slots[[i]]$get_name()
          unallowed <- unallowed_signs(slot_name)
          if (!is.null(unallowed)) {
            add_error(env, paste0(unallowed, " found in ", slot_name))
          } else if (not_cpp_keyword(slot_name)) {
            add_error(env, paste0("Invalid slot name: is a C++ keyword --> ", slot_name))
          } else if (identical(slot_name, env$new_type$name)) {
            add_error(env, paste0("Invalid slot name: cannot be the same as its own type name --> ", slot_name))
          }
        }
      }
    }
    slot_names <- vapply(env$new_type$slots, function(s) s$get_name(), character(1L))
    for (d in unique(slot_names[duplicated(slot_names)])) {
      add_error(env, paste0("Duplicated slot name: ", d))
    }
  }
}

# Layouts: names for the entries of a vector, the dimensions of a matrix/array
# or the elements of a collection. Used as named_vec / named_mat / named_array /
# named_collection (+ named_borrow_*).
# NOTE: no C++ struct; at runtime they are the plain data structures, the names
# only turn y[["name"]] into y[[index]] at translation time
layout_constructors <- c(
  vector = "new_layout", matrix = "new_mat_layout",
  array = "new_array_layout", collection = "new_collection_layout"
)
layout_usages <- c(
  named_vec = "vector", named_borrow_vec = "vector",
  named_mat = "matrix", named_borrow_mat = "matrix",
  named_array = "array", named_borrow_array = "array",
  named_collection = "collection"
)
layout_usage_text <- function(layout) {
  switch(layout$kind,
    vector = sprintf("named_vec(%s) or named_borrow_vec(%s)", layout$name, layout$name),
    matrix = sprintf("named_mat(%s) or named_borrow_mat(%s)", layout$name, layout$name),
    array = sprintf("named_array(%s) or named_borrow_array(%s)", layout$name, layout$name),
    collection = sprintf("named_collection(%s)", layout$name)
  )
}

layout_def <- function(name, kind, base_type, element_type, dimnames) {
  structure(
    list(name = name, kind = kind, base_type = base_type, element_type = element_type,
         dimnames = dimnames, names = dimnames[[1L]], part_of_etr = TRUE),
    class = "layout_def"
  )
}

check_layout_name <- function(name, env) {
  unallowed <- unallowed_signs(name)
  if (!is.null(unallowed)) {
    stop(paste0(unallowed, " found in ", name), call. = FALSE)
  } else if (not_cpp_keyword(name)) {
    stop(paste0("Invalid type name: is a C++ keyword --> ", name), call. = FALSE)
  }
  if (is_builtin_type(env$list[[name]])) {
    stop(paste0("Invalid layout name: is a built-in type --> ", name), call. = FALSE)
  }
  if (!is.null(env$list[[name]])) {
    stop(paste0("Duplicated type name: ", name), call. = FALSE)
  }
}

# one names argument: NULL (no names), the name of a vector layout (reuse its
# names) or an R expression evaluated now
layout_names_arg <- function(expr, what, prefix, env, eval_env) {
  if (is.null(expr)) return(NULL)
  if (is.symbol(expr)) {
    def <- env$list[[as.character(expr)]]
    if (inherits(def, "layout_def")) {
      if (def$kind != "vector") {
        stop(sprintf("%s: %s can only reuse a new_layout() layout, %s is a %s layout",
                     prefix, what, def$name, def$kind), call. = FALSE)
      }
      return(def$names)
    }
  }
  value <- tryCatch(
    eval(expr, eval_env),
    error = function(e) stop(sprintf("%s: evaluating %s failed: %s", prefix, what, conditionMessage(e)), call. = FALSE)
  )
  if (is.null(value)) return(NULL)
  if (!is.character(value) || length(value) == 0L) {
    stop(sprintf("%s: %s has to be a non-empty character vector", prefix, what), call. = FALSE)
  }
  if (anyNA(value) || any(value == "")) {
    stop(sprintf("%s: %s contain NA or empty entries", prefix, what), call. = FALSE)
  }
  if (anyDuplicated(value) != 0L) {
    stop(sprintf("%s: duplicated %s: %s", prefix, what,
                 paste(unique(value[duplicated(value)]), collapse = ", ")), call. = FALSE)
  }
  value
}

parse_layout <- function(code, env, eval_env) {
  constructor <- deparse(code[[1L]])
  kind <- names(layout_constructors)[layout_constructors == constructor]
  proto <- switch(kind,
    vector = function(name, type, names) NULL,
    matrix = function(name, type, rownames = NULL, colnames = NULL) NULL,
    array = function(name, type, dimnames) NULL,
    collection = function(name, type, names) NULL
  )
  mc <- try(match.call(proto, code), silent = TRUE)
  if (inherits(mc, "try-error") || is.null(mc$name) || is.null(mc$type)) {
    stop(sprintf("%s expects (%s), found: %s", constructor,
                 paste(names(formals(proto)), collapse = ", "), deparse1(code)), call. = FALSE)
  }
  name <- deparse(mc$name)
  check_layout_name(name, env)
  prefix <- paste(constructor, name)

  element_type <- NULL
  base_type <- NULL
  if (kind == "collection") {
    element_type <- deparse(mc$type)
    if (!inherits(env$list[[element_type]], "new_type_node")) {
      stop(sprintf("%s: %s is not a type defined with new_type()", prefix, element_type), call. = FALSE)
    }
  } else {
    env$errors <- NULL
    base_type <- resolve_base_type(mc$type, env)
    if (length(env$errors) > 0) {
      stop(sprintf("%s: %s", prefix, combine_strings(env$errors, "\n")), call. = FALSE)
    }
  }

  dimnames <- switch(kind,
    vector = ,
    collection = {
      if (is.null(mc$names)) stop(sprintf("%s: names is required", prefix), call. = FALSE)
      list(layout_names_arg(mc$names, "names", prefix, env, eval_env))
    },
    matrix = list(
      layout_names_arg(mc$rownames, "rownames", prefix, env, eval_env),
      layout_names_arg(mc$colnames, "colnames", prefix, env, eval_env)
    ),
    array = {
      dn <- mc$dimnames
      if (!is.call(dn) || !identical(dn[[1L]], quote(list)) || length(dn) < 2L) {
        stop(sprintf("%s: dimnames has to be written as list(...), one entry per dimension", prefix), call. = FALSE)
      }
      lapply(seq_len(length(dn) - 1L), function(k) {
        layout_names_arg(dn[[k + 1L]], sprintf("dimnames[[%d]]", k), prefix, env, eval_env)
      })
    }
  )
  if (kind %in% c("vector", "collection") && is.null(dimnames[[1L]])) {
    stop(sprintf("%s: names has to be a non-empty character vector", prefix), call. = FALSE)
  }
  if (all(vapply(dimnames, is.null, logical(1L)))) {
    stop(sprintf("%s: at least one dimension needs names", prefix), call. = FALSE)
  }
  layout_def(name, kind, base_type, element_type, dimnames)
}

parse_types <- function(block, fct_input, r_fct, real_type, known_types = list(), eval_env = globalenv(),
                        inner_fct = FALSE) {
  env <- new.env(parent = emptyenv())
  env$list <- known_types
  env$fct_input <- fct_input
  env$inner_fct <- inner_fct
  env$r_fct <- r_fct
  env$real_type <- real_type
  for (i in seq_len(length(block))) {
    row <- block[[i]]
    operator <- try(deparse(row[[1L]]), silent = TRUE)
    if (inherits(operator, "try-error")) {
      stop(sprintf("Cannot resolve type of: %s", deparse(row)), call. = FALSE)
    }
    if (operator %in% c("type", "ref", "const")) {
      env$errors <- NULL
      temp <- parse_type_tree(row, env)
      if (length(env$errors) > 0) {
        temp$error <- combine_strings(env$errors, "\n")
      }
      env$list[[temp$get_name()]] <- temp
    } else if (operator == "new_type") {
      env$errors <- NULL
      parse_new_type(row, env)
      if (length(env$errors) > 0) {
        stop(combine_strings(env$errors, "\n"), call. = FALSE)
      }
      env$new_type$real_type <- real_type
      env$new_type$r_fct <- r_fct
      env$list[[env$new_type$name]] <- env$new_type
    } else if (operator %in% layout_constructors) {
      def <- parse_layout(row, env, eval_env)
      env$list[[def$name]] <- def
    } else {
      stop(sprintf("Found unsupported function %s in %s", operator, deparse(row)), call. = FALSE)
    }
  }
  env$list[setdiff(names(env$list), names(known_types))]
}

# =====================================================================
# fn() surface: argtypes(...) / return(spec)
# parse_types + report every entry that failed to resolve
# =====================================================================
parse_types_with_check <- function(args, fct_input, r_fct, real_type, known_types = list(),
                                   inner_fct = FALSE) {
  l <- parse_types(args, fct_input, r_fct, real_type, known_types, inner_fct = inner_fct)
  stop_on_type_errors(l)
  l
}

stop_on_type_errors <- function(l) {
  msgs <- character(0)
  for (t in l) {
    e <- t$error
    if (!is.null(e) && any(e != "")) {
      msgs <- c(msgs, sprintf("%s, for variable: %s", paste(e[e != ""], collapse = "; "), t$get_name()))
    }
  }
  if (length(msgs)) stop(paste(c("Types for arguments are invalid:", msgs), collapse = "\n"), call. = FALSE)
}

parse_argtypes <- function(obj, fct_input, r_fct, real_type, known_types = list(), inner_fct = FALSE) {
  obj <- as.list(obj)
  stopifnot("Expected 'argtypes' as first entry to fn" = deparse(obj[[1]]) == "argtypes")
  # drop srcref etc. -- parse_types matches on deparse(row[[1]])
  annotations <- lapply(obj[-1], function(x) { attributes(x) <- NULL; x })
  parse_types_with_check(annotations, fct_input, r_fct, real_type, known_types, inner_fct = inner_fct)
}

parse_return <- function(obj, r_fct, real_type, known_types = list(), is_function = FALSE) {
  obj <- as.list(obj)
  target <- "return"
  what <- "fn"
  if (is_function) {
    target <- "returntype"
    what <- "function"
  }
  if (deparse(obj[[1L]]) != target) {
    stop(
      sprintf(
        "Expected '%s' as second entry to %s", target, what
      )
    , call. = FALSE)
  }
  args <- obj[-1]
  if (length(args) != 1L) {
    stop(
      sprintf(
        "%s can only contain one expression", target
      )
    , call. = FALSE)
  }
  # keep the node's $error -- it is reported later as a "Wrong return type" message,
  # not stopped here
  expr <- str2lang(paste0("RETURN_TYPE |> type(", deparse1(args[[1L]]), ")"))
  parse_types(list(expr), fct_input = FALSE, r_fct, real_type, known_types)
}

# =====================================================================
# Build a type ad hoc (no source expression to parse, e.g. inferred
# types of expressions such as subsetting, arithmetic, ...)
# =====================================================================
make_inferred_type <- function(data_struct, base_type, r_fct, real_type) {
  ds <- switch(data_struct,
    scalar = scalar$new(),
    vector = vec$new(),
    range = range_vec$new(),
    matrix = mat$new(),
    array = arr$new()
  )
  ds$base_type <- base_type
  ds$r_fct <- r_fct
  ds$real_type <- real_type
  t <- pre_type_node$new(iterator = FALSE, type_decl = FALSE, fct_input = FALSE, error = NULL)
  t$data_struct <- ds
  t$r_fct <- r_fct
  t$real_type <- real_type
  t
}

# quote(), not a function: the body is only ever consumed via as.list() in
# make_known_types, and codetools doesn't walk quoted expressions, so the DSL
# symbols (new_type, slots, type, vec, the slot names) raise no R CMD check note.
predefined_known_types <- quote({
  new_type(
    uniroot_result,
    slots(
      root |> type(double),
      f_root |> type(double),
      iter |> type(int),
      estim_prec |> type(double)
    )
  )
  # slots must match the hand-written etr::lbfgsb_result struct in
  # etr_bits/Optimization/lbfgsb.hpp
  new_type(
    lbfgsb_result,
    slots(
      par |> type(vec(double)),
      value |> type(double),
      convergence |> type(int),
      counts |> type(vec(int))
    )
  )
  # slots must match etr::value_and_gradient_result in etr_bits/Hessian.hpp
  new_type(
    value_and_gradient_result,
    slots(
      value |> type(double),
      gradient |> type(vec(double))
    )
  )
  # slots must match etr::jacobian_sparse_result / jacobian_banded_result in
  # etr_bits/Derivatives.hpp
  new_type(
    jacobian_sparse_result,
    slots(
      m |> type(int),
      n |> type(int),
      indexptrs |> type(vec(int)),
      indexvals |> type(vec(int)),
      data |> type(vec(double))
    )
  )
  new_type(
    jacobian_banded_result,
    slots(
      n |> type(int),
      mu |> type(int),
      ml |> type(int),
      ldim |> type(int),
      data |> type(vec(double))
    )
  )
  # slots must match etr::cvode_options / etr::ida_options in a2a_sundials.hpp
  new_type(
    cvode_options,
    slots(
      reltol |> type(double),
      abstol |> type(double),
      stiff |> type(logical),
      max_steps |> type(int),
      stats |> type(logical),
      linear_solver |> type(int),
      sensitivity |> type(int)
    )
  )
  new_type(
    ida_options,
    slots(
      reltol |> type(double),
      abstol |> type(double),
      max_steps |> type(int),
      stats |> type(logical),
      linear_solver |> type(int),
      sensitivity |> type(int)
    )
  )
  # slots must match etr::nuts_options / etr::nuts_result in etr_bits/Sampling/Nuts.hpp
  new_type(
    nuts_options,
    slots(
      max_treedepth |> type(int),
      target_accept |> type(double),
      step_size |> type(double),
      adapt_mass |> type(logical),
      n_threads |> type(int)
    )
  )
  new_type(
    nuts_result,
    slots(
      draws |> type(array(double)),
      lp |> type(mat(double)),
      accept_stat |> type(mat(double)),
      treedepth |> type(mat(int)),
      n_leapfrog |> type(mat(int)),
      divergent |> type(mat(logical)),
      step_size |> type(vec(double)),
      inv_metric |> type(mat(double))
    )
  )
  # slots must match etr_bits/Random/{MersenneTwister,Distributions}.hpp
  new_type(
    mersenne_twister,
    slots(
      seed |> type(int)
    )
  )
  new_type(
    normal,
    slots(
      mean |> type(double),
      sd |> type(double)
    )
  )
  new_type(
    uniform,
    slots(
      min |> type(double),
      max |> type(double)
    )
  )
})

# engine state lives outside the slots: slots read-only, no conversion from/to R
random_types <- c("mersenne_twister", "normal", "uniform")

make_known_types <- function(types_fct, r_fct, real_type) {
  types_block <- as.list(wrap_in_block(predefined_known_types))[-1]
  known_types <- parse_types(types_block, fct_input = FALSE, r_fct, real_type)
  for (nm in names(known_types)) {
    if (inherits(known_types[[nm]], "new_type_node")) {
      known_types[[nm]]$part_of_etr <- TRUE
      known_types[[nm]]$scalar_template <- nm == "uniroot_result"
      if (nm %in% random_types) {
        known_types[[nm]]$read_only <- TRUE
        known_types[[nm]]$r_transferable <- FALSE
      }
    }
  }
  if (!is.null(types_fct)) {
    types_block <- as.list(wrap_in_block(body(types_fct)))[-1]
    known_types <- c(known_types, parse_types(types_block, fct_input = FALSE, r_fct, real_type,
                                              known_types = known_types, eval_env = environment(types_fct)))
  }
  known_types
}

