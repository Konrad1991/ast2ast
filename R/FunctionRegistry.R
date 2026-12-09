# Argument names for matching named arguments like R (#48): R's names,
# reduced to the arguments ast2ast supports, in ast2ast's positional order.
# Not listed: no named arguments. "...": the function reads its names itself.
r_arg_names <- list(
  # allocation / sequences
  "vector" = c("mode", "length"),
  "numeric" = "length", "integer" = "length", "logical" = "length",
  "matrix" = c("data", "nrow", "ncol"),
  "array" = c("data", "dim"),
  "rep" = c("x", "times"),
  "seq_len" = "length.out",
  "seq_along" = "along.with",
  "c" = "...",
  # one-argument math / helpers
  "sin" = "x", "asin" = "x", "sinh" = "x", "cos" = "x", "acos" = "x", "cosh" = "x",
  "tan" = "x", "atan" = "x", "tanh" = "x", "log" = "x", "sqrt" = "x", "abs" = "x",
  "sign" = "x", "exp" = "x", "floor" = "x", "ceiling" = "x", "trunc" = "x", "round" = "x",
  "lgamma" = "x", "gamma" = "x", "digamma" = "x", "trigamma" = "x",
  "lfactorial" = "x", "factorial" = "x", "log1p" = "x", "expm1" = "x", "logsumexp" = "x",
  "beta" = c("a", "b"), "lbeta" = c("a", "b"), "choose" = c("n", "k"), "lchoose" = c("n", "k"),
  "length" = "x", "dim" = "x", "nrow" = "x", "ncol" = "x",
  "is.na" = "x", "is.nan" = "x", "is.infinite" = "x", "is.finite" = "x",
  "as.numeric" = "x", "as.integer" = "x", "as.logical" = "x",
  "print" = "x",
  # reductions / transforms
  "mean" = "x", "cumsum" = "x", "rev" = "x", "which" = "x", "which.max" = "x", "which.min" = "x",
  "colSums" = "x", "rowSums" = "x", "colMeans" = "x", "rowMeans" = "x",
  "sort" = c("x", "decreasing", "method"),
  "ifelse" = c("test", "yes", "no"),
  # linear algebra
  "t" = "x", "chol" = "x", "crossprod" = "x", "tcrossprod" = "x", "det" = "x",
  "diag" = c("x", "nrow", "ncol"),
  "get_diag" = "x",
  "solve" = c("a", "b"),
  "backsolve" = c("r", "x"),
  "forwardsolve" = c("l", "x"),
  # interpolation / solvers / optimizers
  "cmr" = c("point", "x", "y"),
  "uniroot" = c("f", "interval", "tol", "maxiter", "data"),
  "nnls" = c("a", "b"),
  "lbfgsb" = c("f", "x", "lower", "upper", "maxit", "factr", "pgtol", "lmm", "data"),
  "pso" = c("f", "lower", "upper", "ngen", "npop", "error_threshold", "global", "seed", "data"),
  "nuts" = c("f", "theta0", "n_warmup", "n_samples", "n_chains", "seed", "options", "data"),
  "jacobian" = "...", "jacobian_sparse" = "...", "jacobian_banded" = "...",
  # functionals
  "Reduce" = c("f", "x"),
  "Filter" = c("f", "x"),
  "apply" = c("f", "MARGIN", "x")
)

# R-like matching (#48): exact names fill their slot, the unnamed rest fills
# the free slots in order. Returns the new argument order or an error string.
match_call_args <- function(fct, given, expected) {
  n <- length(given)
  if (is.null(given) || all(given == "") || identical(expected, "...")) return(seq_len(n))
  if (all(is.na(expected))) return(sprintf("%s does not take named arguments", fct))
  slots <- rep(NA_integer_, max(length(expected), n))
  for (i in which(given != "")) {
    idx <- match(given[[i]], expected)
    if (is.na(idx)) {
      return(sprintf("Unknown argument '%s' for %s%s", given[[i]], fct, did_you_mean(given[[i]], expected)))
    }
    if (!is.na(slots[idx])) return(sprintf("Argument '%s' of %s is given twice", given[[i]], fct))
    slots[idx] <- i
  }
  for (i in which(given == "")) slots[which(is.na(slots))[1L]] <- i
  order <- slots[seq_len(n)]
  if (anyNA(order)) {
    return(sprintf("Argument '%s' of %s is missing, but a later argument is given",
                   expected[which(is.na(order))[1L]], fct))
  }
  order
}

# Appends name = default for every slot that is neither named nor filled by an
# unnamed argument; match_call_args sorts them afterwards
fill_default_args <- function(code, operator, function_registry) {
  defaults <- function_registry$get_defaults(operator)
  if (is.null(defaults)) return(code)
  expected <- function_registry$expected_arg_names(operator)
  given <- names(code)[-1L]
  if (is.null(given)) given <- rep("", length(code) - 1L)
  filled <- rep(FALSE, length(expected))
  idx <- match(given[given != ""], expected)
  filled[idx[!is.na(idx)]] <- TRUE
  free <- which(!filled)
  filled[free[seq_len(min(sum(given == ""), length(free)))]] <- TRUE
  for (nm in names(defaults)) {
    if (!filled[[match(nm, expected)]]) code[[nm]] <- defaults[[nm]]
  }
  code
}

# Singleton class holding all information of a function required
# ========================================================================
Functions <- R6::R6Class(
  "Functions",
  public = list(
    function_names = NULL,
    number_of_args = list(),
    arg_names = list(),
    type_infer_fcts = NULL,
    type_check_fcts = NULL,
    groups = NULL,
    cpp_names = NULL,
    deriv_possibles = NULL,
    thread_safes = NULL,
    valid_fn_contexts = NULL,
    docus = list(),
    defaults = list(),

    initialize = function() {},
    add = function(name, num_args, arg_names, infer_fct,
                   check_fct, group, cpp_name, deriv_possible = TRUE,
                   valid_fn_context = FALSE, docu = NULL, thread_safe = TRUE,
                   defaults = NULL) {
      if (!is.null(defaults)) self$defaults[[name]] <- defaults
      self$function_names <- c(self$function_names, name)
      self$number_of_args[[length(self$number_of_args) + 1]] <- num_args
      self$arg_names[[length(self$arg_names) + 1]] <- arg_names
      self$type_infer_fcts <- c(self$type_infer_fcts, infer_fct)
      self$type_check_fcts <- c(self$type_check_fcts, check_fct)
      self$groups <- c(self$groups, group)
      self$cpp_names <- c(self$cpp_names, cpp_name)
      self$deriv_possibles <- c(self$deriv_possibles, deriv_possible)
      self$thread_safes <- c(self$thread_safes, thread_safe)
      self$valid_fn_contexts <- c(self$valid_fn_contexts, valid_fn_context)
      # single-bracket + list() so a NULL docu keeps its slot (never `[[`)
      self$docus[length(self$docus) + 1] <- list(docu)
    },

    permitted_fcts = function() self$function_names,
    expected_n_args = function(name) {
      self$number_of_args[which(self$function_names == name)]
    },
    expected_arg_names = function(name) {
      if (name %in% names(r_arg_names)) return(r_arg_names[[name]])
      self$arg_names[which(self$function_names == name)][[1]]
    },
    check_fct = function(name) {
      self$type_check_fcts[which(self$function_names == name)][[1]]
    },
    infer_fct = function(name) {
      self$type_infer_fcts[which(self$function_names == name)][[1]]
    },
    get_cpp_name = function(name) {
      self$cpp_names[which(self$function_names == name)]
    },
    # named list: argument name -> R expression filled in when the argument is missing
    get_defaults = function(name) {
      self$defaults[[name]]
    },
    get_docu = function(name) {
      idx <- which(self$function_names == name)
      if (length(idx) == 0) {
        return(NULL)
      }
      self$docus[[idx]]
    },
    deriv_possible = function(name) {
      idx <- which(self$function_names == name)
      if (identical(idx, integer())) {
        return(TRUE)
      }
      self$deriv_possibles[idx]
    },
    # FALSE: touches the R API at runtime (e.g. R_alloc), so not callable inside pmap
    thread_safe = function(name) {
      idx <- which(self$function_names == name)
      if (length(idx) == 0) {
        return(TRUE)
      }
      isTRUE(self$thread_safes[idx])
    },
    valid_fn_context = function(name) {
      idx <- which(self$function_names == name)
      if (length(idx) == 0) {
        return(FALSE)
      }
      isTRUE(self$valid_fn_contexts[idx])
    },
    is_group_functions = function(name) {
      idx <- which(self$function_names == name)
      if (identical(idx, integer())) {
        return(FALSE)
      }
      self$groups[which(self$function_names == name)] == "function_node"
    },
    is_binary = function(name) {
      idx <- which(self$function_names == name)
      if (identical(idx, integer())) {
        return(FALSE)
      }
      self$groups[which(self$function_names == name)] == "binary_node"
    },
    is_unary = function(name) {
      idx <- which(self$function_names == name)
      if (identical(idx, integer())) {
        return(FALSE)
      }
      self$groups[which(self$function_names == name)] == "unary_node"
    },
    is_nullary = function(name) {
      idx <- which(self$function_names == name)
      if (identical(idx, integer())) {
        return(FALSE)
      }
      self$groups[which(self$function_names == name)] == "nullary_node"
    }
  )
)
function_registry_global <- Functions$new()

# Helper functions
# ===================================================================================
mock <- function(node, vars_types_list, info_env) {}

is_type <- function(node, vars_types_list, check_type) {
  if (inherits(node, "variable_node")) {
    name <- ifelse(is.symbol(node$name), deparse(node$name), node$name)
    type <- vars_types_list[[name]]
    if (inherits(type, "pre_type_node")) {
      if (type$get_base_type() == check_type) {
        return(TRUE)
      }
    }
    return(FALSE)
  } else {
    node$internal_type$get_base_type() == check_type
  }
}

is_Inf <- function(node, vars_types_list) {
  is_type(node, vars_types_list, "Inf")
}
is_NaN <- function(node, vars_types_list) {
  is_type(node, vars_types_list, "NaN")
}
is_NA <- function(node, vars_types_list) {
  is_type(node, vars_types_list, "NA")
}
is_char <- function(node, vars_types_list) {
  is_type(node, vars_types_list, "character")
}
is_charNANaNInf <- function(node, vars_types_list) {
  is_char(node, vars_types_list) || is_NA(node, vars_types_list) ||
    is_NaN(node, vars_types_list) || is_Inf(node, vars_types_list)
}
is_int <- function(node, vars_types_list) {
  is_type(node, vars_types_list, "integer") || is_type(node, vars_types_list, "int")
}
is_double <- function(node, vars_types_list) {
  is_type(node, vars_types_list, "double")
}
is_num <- function(node, vars_types_list) {
  is_type(node, vars_types_list, "numeric") || is_double(node, vars_types_list)
}

find_var_through_subsetting <- function(node) {
  if (inherits(node, "variable_node")) {
    return(deparse(node$name))
  } else if (inherits(node, "unary_node")) {
    return(find_var_through_subsetting(node$obj))
  } else if (inherits(node, "binary_node") && node$operator != "$") {
    return(find_var_through_subsetting(node$left_node))
  } else if (inherits(node, "function_node")) {
    return(find_var_through_subsetting(node$args[[1]]))
  }
  NULL
}

is_data_structs <- function(node, vars_types_list, data_structs) {
  var_name <- find_var_through_subsetting(node)
  if (!is.null(var_name)) {
    type <- vars_types_list[[var_name]]
    if (inherits(type, "pre_type_node")) {
      if (type$get_data_struct() %in% data_structs) {
        return(TRUE)
      }
    }
    FALSE
  } else {
    node$internal_type$get_data_struct() %in% data_structs
  }
}
is_vec_mat_or_array_internal_type <- function(node, vars_types_list) {
  allowed <- c("matrix", "vector", "vec", "mat", "array", "borrow_vec", "borrow_vector", "borrow_mat", "borrow_matrix", "borrow_array")
  if (inherits(node, "variable_node")) {
    res <- is_data_structs(node, vars_types_list, allowed)
    return(res)
  }
  it <- node$internal_type
  if (!inherits(it, "pre_type_node")) {
    return(FALSE)
  }
  data_struct <- it$get_data_struct()
  if (!(data_struct %in% c("vector", "matrix", "array"))) return(FALSE)
  TRUE
}
is_vec_internal_type <- function(node, vars_types_list) {
  if (inherits(node, "variable_node")) {
    res <- is_data_structs(node, vars_types_list, c("vector", "vec", "borrow_vec", "borrow_vector"))
    return(res)
  }
  it <- node$internal_type
  if (!inherits(it, "pre_type_node")) {
    return(FALSE)
  }
  data_struct <- it$get_data_struct()
  if (data_struct != "vector") return(FALSE)
  TRUE
}
is_mat_internal_type <- function(node, vars_types_list) {
  if (inherits(node, "variable_node")) {
    res <- is_data_structs(node, vars_types_list, c("matrix", "mat", "borrow_matrix", "borrow_mat"))
    return(res)
  }
  it <- node$internal_type
  if (!inherits(it, "pre_type_node")) {
    return(FALSE)
  }
  data_struct <- it$get_data_struct()
  if (data_struct != "matrix") return(FALSE)
  TRUE 
}
is_array_internal_type <- function(node, vars_types_list) {
  if (inherits(node, "variable_node")) {
    res <- is_data_structs(node, vars_types_list, c("array", "borrow_array"))
    return(res)
  }
  it <- node$internal_type
  if (!inherits(it, "pre_type_node")) {
    return(FALSE)
  }
  data_struct <- it$get_data_struct()
  if (data_struct != "array") return(FALSE)
  TRUE 
}

compare_types_passed_to_fn <- function(node, type1, type2, allow_borrow_to_owned = FALSE) {

  # nothing to compare against -- infer_fct already flagged the real problem
  if (is.null(type1) || is.null(type2)) return()

  if (inherits(type1, "pre_type_node") && inherits(type2, "pre_type_node")) {
    is_ds <- type2$get_data_struct_verbose()
    should_ds <- type1$get_data_struct_verbose()
    if (type1$get_data_struct() != type2$get_data_struct()) {
      node$error <- sprintf("Found a type mismatch: expected %s got %s", type1$get_data_struct(), type2$get_data_struct())
    }
    # NOTE: no borrow_to_owned by default; uniroot & co. deduce one T from fn and data
    else if (!same_data_struct(is_ds, should_ds) &&
      !(allow_borrow_to_owned && borrow_to_owned(is_ds, should_ds))) {
      node$error <- sprintf("Found a type mismatch: expected %s got %s",
        normalize_data_struct(type1$get_data_struct_verbose()), normalize_data_struct(type2$get_data_struct_verbose()))
    }
    else if (type1$get_data_struct() == "collection" && type2$get_data_struct() == "collection") {
      nt_t1 <- type1$data_struct$type
      nt_t2 <- type2$data_struct$type
      if (nt_t1 != nt_t2) {
        node$error <- sprintf("Found a type mismatch: expected %s got %s", nt_t1, nt_t2)
      }
    }
    else if (type1$get_data_struct() %in% c("scalar", "vector", "matrix", "array") &&
      type2$get_data_struct() %in% c("scalar", "vector", "matrix", "array")) {
      if (!same_base_type(type1$get_base_type(), type2$get_base_type())) {
        node$error <- sprintf("Mismatched base types: expected %s got %s", type1$get_base_type(), type2$get_base_type())
      }
    }
  }
  else if (inherits(type1, "new_type_node") && inherits(type2, "new_type_node")) {
    if (type1$get_data_struct() != type2$get_data_struct()) {
      node$error <- sprintf("Mismatched new types: expected %s got %s", type1$get_data_struct(), type2$get_data_struct())
    }
  }
  else if (class(type1)[[1L]] != class(type2)[[1L]]) { # index so that R6 is ignored
    node$error <- sprintf("Mismatched types: expected %s got %s", class(type1)[[1L]], class(type2)[[1L]])
  }

}

# Check functions
# ===================================================================================
check_functional_fn <- function(fn, expect, label) {
  af <- fn$args_f
  nm <- fn$fct_name
  if (length(af) != length(expect)) {
    return(sprintf(
      "%s: the function %s has to take %d argument%s, but takes %d",
      label, nm, length(expect), if (length(expect) == 1L) "" else "s", length(af)
    ))
  }
  for (i in seq_along(expect)) {
    a <- af[[i]]
    e <- expect[[i]]
    if (inherits(e, "new_type_node")) {
      if (!inherits(a, "new_type_node") || !identical(a$name, e$name)) {
        return(sprintf("%s: argument %d of %s has to be of type %s", label, i, nm, e$name))
      }
      next
    }
    if (!inherits(a, "pre_type_node")) {
      return(sprintf("%s: argument %d of %s is %s and cannot be used here", label, i, nm, class(a)[1]))
    }
    if (!is.null(e$data_struct) && a$get_data_struct() != e$data_struct) {
      return(sprintf(
        "%s: argument %d of %s has to be a %s, but is a %s",
        label, i, nm, e$data_struct, a$get_data_struct()
      ))
    }
    if (!is.null(e$base_type) && !same_base_type(a$get_base_type(), e$base_type)) {
      return(sprintf(
        "%s: argument %d of %s has to contain %s, but contains %s",
        label, i, nm, e$base_type, a$get_base_type()
      ))
    }
  }
  NULL
}

check_assignment <- function(node, vars_types_list, info_env) {
  if (!(node$context %in% c("<-", "=", "{"))) {
    node$error <- "assignments cannot be done within another function"
  }
  var_name <- find_var_lhs(node)
  type <- vars_types_list[[var_name]]
  if (inherits(type, c("pre_type_node", "new_type_node")) && type$get_iterator()) {
    node$error <- "You cannot assign to an index variable"
  }
  if (inherits(type, c("pre_type_node", "new_type_node")) && type$get_const_or_mut() == "const") {
    node$error <- "You cannot assign to a constant variable"
  }
  right_node_type <- node$right_node$internal_type
  if (inherits(type, "pre_type_node") && inherits(right_node_type, "new_type_node")) {
    node$error <- sprintf(
      "Found incompatible types. On the left side: %s(%s) and on the right side: %s",
      type$get_data_struct(), type$get_base_type(), right_node_type$get_data_struct()
    )
  }
  if (inherits(type, "pre_type_node") && inherits(right_node_type, "pre_type_node")) {
    if (type$get_data_struct() != "collection" && right_node_type$get_data_struct() == "collection") {
      collection_type <- right_node_type$data_struct # don't use the get function as this calls self$data_struct$get_data_struct 
      node$error <- sprintf(
        "Found incompatible types. On the left side: %s(%s) and on the right side: collection(%s)",
        type$get_data_struct(), type$get_base_type(), collection_type$type
      )
    }
    # Only a plain reassignment of a *fixed*-type variable can genuinely
    # mismatch: a subset/slice assignment (m[i, ] <- v) writes a vector-shaped
    # target, and an *inferred* variable that later widens is already covered
    # by the "Promoted the type of variable ..." warning -- flagging it here
    # too is noise.
    lhs_is_plain_var <- inherits(node$left_node, "variable_node") ||
      (inherits(node$left_node, "binary_node") && identical(node$left_node$operator, "type"))
    lhs_is_fixed <- isTRUE(type$get_type_decl()) || isTRUE(type$get_fct_input())
    fits <- !(lhs_is_plain_var && lhs_is_fixed) || rhs_fits_lhs(
      type$get_base_type(), type$get_data_struct(),
      right_node_type$get_base_type(), right_node_type$get_data_struct()
    )
    if (!fits) {
      line <- try(node$stringify(), silent = TRUE)
      if (inherits(line, "try-error")) line <- ""
      warning(sprintf(
        "%s\nVariable %s has the fixed type %s(%s), but a %s(%s) is assigned to it",
        line, find_var_lhs(node), type$get_data_struct(), type$get_base_type(),
        right_node_type$get_data_struct(), right_node_type$get_base_type()
      ))
    }
  }
  if (inherits(type, "pre_type_node") && inherits(right_node_type, "fn_node")) {
    node$error <- sprintf(
      "Found incompatible types. On the left side: %s(%s) and on the right side: the inner function %s",
      type$get_data_struct(), type$get_base_type(), right_node_type$fct_name
    )
  }
}

check_subsetting <- function(node, vars_types_list, info_env) {
  if (inherits(node, "binary_node")) {
    left_internal_type <- node$left_node$internal_type
    collection_ok <- node$operator %in% c("[[", "at") &&
      inherits(left_internal_type, "pre_type_node") &&
      left_internal_type$get_data_struct() == "collection"

    if (left_internal_type$get_data_struct() == "scalar") {
      cfp <- if (inherits(node$left_node, "binary_node")) {
        choose_fast_path(node$right_node$internal_type)
      } else {
        FALSE
      }
      if (inherits(node, "binary_node") && inherits(node$left_node, "binary_node") &&
        is_at_or_double_bracket(node$operator) && is_at_or_double_bracket(node$left_node$operator)) {
        node$error <- sprintf(
          "You cannot subset a scalar value: %s always yields a scalar, so the following %s has nothing to index.",
          node$left_node$operator, node$operator
        )
      } else if (cfp) {
        reason <- if (node$left_node$operator == "[") {
          "with a single scalar index, [ takes the fast path and behaves like [[, yielding a scalar"
        } else {
          sprintf("%s yields a scalar", node$left_node$operator)
        }
        node$error <- sprintf(
          "You cannot subset a scalar value: %s, so the following %s has nothing to index.",
          reason, node$operator
        )
      } else {
        # NOTE: maybe to be 100% sure check that this is really a variable which is tried to be subsetted
        node$error <- "You cannot subset a scalar value"
      }
    } else if (!is_vec_mat_or_array_internal_type(node$left_node, vars_types_list) && !collection_ok) {
      node$error <- "You can only subset variables of type array, matrix or vector"
      # TODO: this requires a better error message. As when someone writes collection_var[1] than the user gets told
      # that one can only subset arrays, matrices or vectors. This sounds like collections cannot be subsetted at all
    }
  } else if (inherits(node, "function_node")) {
    left_internal_type <- node$args[[1]]$internal_type

    if (left_internal_type$get_data_struct() == "scalar") {
      cfp <- if (inherits(node$args[[1]], c("binary_node", "function_node"))) {
        choose_fast_path(lapply(node$args[-1], function(a) a$internal_type))
      } else {
        FALSE
      }
      if (inherits(node$args[[1]], c("binary_node", "function_node")) &&
        is_at_or_double_bracket(node$operator) && is_at_or_double_bracket(node$args[[1]]$operator)) {
        node$error <- sprintf(
          "You cannot subset a scalar value: %s always yields a scalar, so the following %s has nothing to index.",
          node$args[[1]]$operator, node$operator
        )
      } else if (cfp) {
        reason <- if (node$args[[1]]$operator == "[") {
          "with a single scalar index, [ takes the fast path and behaves like [[, yielding a scalar"
        } else {
          sprintf("%s yields a scalar", node$args[[1]]$operator)
        }
        node$error <- sprintf(
          "You cannot subset a scalar value: %s, so the following %s has nothing to index.",
          reason, node$operator
        )
      } else {
        # TODO: see above
        node$error <- "You cannot subset a scalar value"
      }
    } else if (!is_vec_mat_or_array_internal_type(node$args[[1]], vars_types_list)) {
      # TODO: see above
      node$error <- "You can only subset variables of type array, matrix or vector"
    }
    for (i in 2L:length(node$args)) {
      # TODO: see above
      if (is_charNANaNInf(node$args[[i]], vars_types_list)) {
        node$error <- "You cannot use character/NA/NaN/Inf entries for subsetting"
      }
    }
  }
}

check_operand_type <- function(type, node, side = "", allow_collection = FALSE,
                               allow_char = FALSE, allow_NA_NaN_Inf = FALSE) {
  if (is.character(type)) return(type) # propagate a nested infer() error instead of masking it below
  label <- if (side == "") "type" else paste0(side, " type")
  if (inherits(type, "new_type_node")) {
    return(sprintf("Found unsupported %s %s in: %s", label, type$name, node$stringify()))
  }
  if (inherits(type, "fn_node")) {
    return(sprintf("Found unsupported %s in: %s", label, node$stringify()))
  }
  if (!inherits(type, "pre_type_node")) {
    return(sprintf("Found unsupported %s in: %s", label, node$stringify()))
  }
  if (type$get_data_struct() != "collection") {
    rejected <- c(if (!allow_char) "character", if (!allow_NA_NaN_Inf) c("NA", "NaN", "Inf"))
    if (type$get_base_type() %in% rejected) {
      return(sprintf("You cannot use character/NA/NaN/Inf entries in %s in: %s", label, node$stringify()))
    }
  }
  if (!allow_collection && type$get_data_struct() == "collection") {
    return(sprintf("Found unsupported %s collection(%s) in: %s", label, type$data_struct$type, node$stringify()))
  }
  NULL
}
check_matrix_arg <- function(node, vars_types_list, info_env) {
  if (!is_mat_internal_type(node$obj, vars_types_list)) {
    node$error <- sprintf("You can only call %s on a matrix", node$operator)
  }
}

# Infer functions
# ===================================================================================
# y[["S30"]] on a named_vec -> y[[13L]]; the literal node is replaced in place
resolve_name_index <- function(node, left_type_node) {
  idx_node <- node$right_node
  if (!is_name_index(idx_node)) return(NULL)
  layout <- layout_of(left_type_node)
  if (is.null(layout)) {
    return(sprintf("String index %s is only allowed on a named_vec / named_borrow_vec in: %s",
                   idx_node$stringify(), node$stringify()))
  }
  if (layout$kind %in% c("matrix", "array")) {
    return(sprintf("%s layout %s: index every dimension, e.g. m[[\"row\", \"col\"]], in: %s",
                   layout$kind, layout$name, node$stringify()))
  }
  res <- resolve_names(idx_node, layout$names, layout, "", node)
  if (is.character(res)) return(res)
  node$right_node <- res
  NULL
}

is_character_literal <- function(node) {
  inherits(node, "literal_node") && node$literal_type == "character"
}

# "a" or c("a", "b", 3L); a c() without strings stays a plain index
is_name_index <- function(idx_node) {
  if (is_character_literal(idx_node)) return(TRUE)
  inherits(idx_node, "function_node") && idx_node$operator == "c" &&
    any(vapply(idx_node$args, is_character_literal, logical(1L)))
}

# returns the resolved index node or an error string
resolve_names <- function(idx_node, names, layout, where, node) {
  if (is_character_literal(idx_node)) {
    return(name_to_index_node(idx_node, names, layout, where, node))
  }
  for (i in seq_along(idx_node$args)) {
    if (!is_character_literal(idx_node$args[[i]])) next
    res <- name_to_index_node(idx_node$args[[i]], names, layout, where, node)
    if (is.character(res)) return(res)
    idx_node$args[[i]] <- res
  }
  idx_node
}

# m[["t1", "S30"]] / a[["b", i, "t3"]] / m[c("t1", "t2"), "S30"] on a named
# matrix/array: each string is resolved with the names of its dimension
resolve_dim_indices <- function(node, obj_type) {
  idx_args <- seq_along(node$args)[-1L]
  is_name <- vapply(node$args[idx_args], is_name_index, logical(1L))
  if (!any(is_name)) return(NULL)
  layout <- layout_of(obj_type)
  if (is.null(layout) || !(layout$kind %in% c("matrix", "array"))) {
    return(sprintf("String indices are only allowed on a named_mat / named_array in: %s", node$stringify()))
  }
  if (length(idx_args) != length(layout$dimnames)) {
    return(sprintf("%s layout %s has %d dimensions, found %d indices in: %s",
                   layout$kind, layout$name, length(layout$dimnames), length(idx_args), node$stringify()))
  }
  for (k in seq_along(idx_args)[is_name]) {
    names_k <- layout$dimnames[[k]]
    if (is.null(names_k)) {
      return(sprintf("Dimension %d of layout %s has no names in: %s", k, layout$name, node$stringify()))
    }
    res <- resolve_names(node$args[[idx_args[[k]]]], names_k, layout, sprintf(" (dimension %d)", k), node)
    if (is.character(res)) return(res)
    node$args[[idx_args[[k]]]] <- res
  }
  NULL
}

# a string literal -> integer literal node via the names of one dimension
name_to_index_node <- function(idx_node, names, layout, where, node) {
  value_name <- remove_double_quotes(idx_node$name)
  idx <- match(value_name, names)
  if (is.na(idx)) {
    distance <- utils::adist(value_name, names)[1L, ]
    closest <- names[which.min(distance)]
    return(sprintf("Unknown name '%s'%s for layout %s. Did you mean '%s'? In: %s",
                   value_name, where, layout$name, closest, node$stringify()))
  }
  new_idx <- literal_node$new(as.integer(idx))
  for (field in c("context", "real_type", "pre_translate_line", "location", "source_line", "wrap")) {
    new_idx[[field]] <- idx_node[[field]]
  }
  new_idx
}


infer_subsetting <- function(node, vars_list, info_env, function_registry) {
  if (inherits(node, "binary_node")) {
    left_type_node <- infer(node$left_node, vars_list, info_env, function_registry)
    err <- check_operand_type(left_type_node, node, "left", allow_collection = TRUE)
    if (!is.null(err)) return(err)
    err <- resolve_name_index(node, left_type_node)
    if (!is.null(err)) return(err)
    right_type_node <- infer(node$right_node, vars_list, info_env, function_registry)
    err <- check_operand_type(right_type_node, node, "right")
    if (!is.null(err)) return(err)
    if (left_type_node$get_data_struct() == "collection") {
      if (!(node$operator %in% c("[[", "at"))) {
        return(sprintf("Found unsupported subsetting: %s", node$stringify()))
      }
      t <- left_type_node$data_struct$element_type
      node$internal_type <- t
      return(t)
    }
    t <- make_inferred_type("vector", left_type_node$get_base_type(), info_env$r_fct, info_env$real_type)
    if (!inherits(t, "pre_type_node")) {
      return(sprintf("Found unsupported subsetting: %s", node$stringify()))
    }
    if (any(node$operator == c("[[", "at"))) {
      t$set_data_struct("scalar")
    }
    # Choosing the fast path
    if (choose_fast_path(right_type_node)) {
      t$set_data_struct("scalar")
    }
    node$internal_type <- t
    return(t)
  } else if (inherits(node, "function_node")) {
    err <- resolve_dim_indices(node, infer(node$args[[1L]], vars_list, info_env, function_registry))
    if (!is.null(err)) return(err)
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    type_first_arg <- all_types[[1]]
    err <- check_operand_type(type_first_arg, node, "subsetted", allow_collection = TRUE)
    if (!is.null(err)) return(err)
    if (type_first_arg$get_data_struct() == "collection") {
      return(sprintf("Found unsupported subsetting: %s", node$stringify()))
    }
    t <- make_inferred_type("matrix", type_first_arg$get_base_type(), info_env$r_fct, info_env$real_type)
    if (length(all_types) > 3L) {
      t$set_data_struct("array")
    }
    if (any(node$operator == c("[[", "at"))) {
      t$set_data_struct("scalar")
    }
    if (choose_fast_path(all_types[-1])) {
      t$set_data_struct("scalar")
    }
    node$internal_type <- t
    return(t)
  } else {
    return(sprintf("Found unsupported subsetting: %s", node$stringify()))
  }
}
infer_dollar <- function(node, vars_list, info_env, function_registry) {
  left_type <- infer(node$left_node, vars_list, info_env, function_registry)
  if (is.character(left_type)) return(left_type)
  if (!inherits(left_type, "new_type_node")) {
    return(sprintf("Found unsupported left type in: %s", node$stringify()))
  }
  field_name <- node$right_node$name
  if (is.symbol(field_name)) field_name <- deparse(field_name)
  slot <- Find(function(s) s$get_name() == field_name, left_type$slots)
  if (is.null(slot)) {
    return(sprintf("%s has no field named %s", left_type$name, field_name))
  }
  node$internal_type <- slot
  node$right_node$internal_type <- slot # cache so infer() on the field-name node alone (see variable_node branch) doesn't need vars_list
  return(slot)
}
infer_unary_math <- function(node, vars_list, info_env, function_registry) {
  inner_type <- infer(node$obj, vars_list, info_env, function_registry)
  err <- check_operand_type(inner_type, node)
  if (!is.null(err)) return(err)
  t <- make_inferred_type(inner_type$get_data_struct(), "double", info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}
infer_unary_minus <- function(node, vars_list, info_env, function_registry) {
  inner_type <- infer(node$obj, vars_list, info_env, function_registry)
  # -Inf inside c(); a bare scalar Inf is still rejected by type_list_checks
  err <- check_operand_type(inner_type, node, allow_NA_NaN_Inf = TRUE)
  if (!is.null(err)) return(err)
  base_type <- inner_type$get_base_type()
  if (base_type == "logical") base_type <- "int"
  t <- make_inferred_type(inner_type$get_data_struct(), base_type, info_env$r_fct, info_env$real_type) 
  node$internal_type <- t
  return(t)
}
is_range_type <- function(t) {
  inherits(t, "pre_type_node") && inherits(t$data_struct, "range_vec")
}
strip_range <- function(t) {
  if (!is_range_type(t)) return(t)
  t <- t$clone(deep = TRUE)
  t$set_data_struct("vector")
  t
}
is_int_scalar_type <- function(t) {
  inherits(t, "pre_type_node") && t$get_data_struct() == "scalar" &&
    t$get_base_type() %in% c("int", "integer")
}
# mirrors IsAffineRangeOp in BinaryCalculations.hpp: range +-* int scalar stays a range
is_affine_range_op <- function(operator, l, r) {
  operator %in% c("+", "-", "*") &&
    ((is_range_type(l) && is_int_scalar_type(r)) || (is_int_scalar_type(l) && is_range_type(r)))
}
infer_binary_math <- function(node, vars_list, info_env, function_registry) {
  left_type <- infer(node$left_node, vars_list, info_env, function_registry)
  err <- check_operand_type(left_type, node, "left")
  if (!is.null(err)) return(err)
  right_type <- infer(node$right_node, vars_list, info_env, function_registry)
  err <- check_operand_type(right_type, node, "right")
  if (!is.null(err)) return(err)
  if (is_affine_range_op(node$operator, left_type, right_type)) {
    t <- make_inferred_type("range", "integer", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  }
  l_type <- strip_range(left_type)$clone(deep = TRUE)
  r_type <- strip_range(right_type)$clone(deep = TRUE)
  if (l_type$get_base_type() == "logical") l_type$set_base_type("integer")
  if (r_type$get_base_type() == "logical") r_type$set_base_type("integer")
  if (node$operator %in% c("/", "^", "beta", "lbeta", "choose", "lchoose")) {
    l_type$set_base_type("double")
    r_type$set_base_type("double")
  }
  common_t <- common_type(l_type, r_type)
  node$internal_type <- common_t
  return(common_t)
}
infer_minus <- function(node, vars_list, info_env, function_registry) {
  if (inherits(node, "binary_node")) {
    return(infer_binary_math(node, vars_list, info_env, function_registry))
  } else if (inherits(node, "unary_node")) {
    return(infer_unary_minus(node, vars_list, info_env, function_registry))
  }
}
infer_check_type <- function(node, vars_list, info_env, function_registry) {
  inner_type <- infer(node$obj, vars_list, info_env, function_registry)
  err <- check_operand_type(inner_type, node)
  if (!is.null(err)) return(err)
  t <- make_inferred_type(inner_type$get_data_struct(), "logical", info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}
infer_comparison <- function(node, vars_list, info_env, function_registry) {
  left_type <- infer(node$left_node, vars_list, info_env, function_registry)
  err <- check_operand_type(left_type, node, "left")
  if (!is.null(err)) return(err)
  right_type <- infer(node$right_node, vars_list, info_env, function_registry)
  err <- check_operand_type(right_type, node, "right")
  if (!is.null(err)) return(err)
  common_type <- "logical"
  common_data_struct <- "scalar"
  if ("vector" %in% c(left_type$get_data_struct(), right_type$get_data_struct())) {
    common_data_struct <- "vector"
  }
  if ("matrix" %in% c(left_type$get_data_struct(), right_type$get_data_struct())) {
    common_data_struct <- "matrix"
  }
  if ("array" %in% c(left_type$get_data_struct(), right_type$get_data_struct())) {
    common_data_struct <- "array"
  }
  t <- make_inferred_type(common_data_struct, common_type, info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}
infer_and_or_scalar <- function(node, vars_list, info_env, function_registry) {
  left_type <- infer(node$left_node, vars_list, info_env, function_registry)
  err <- check_operand_type(left_type, node, "left")
  if (!is.null(err)) return(err)
  right_type <- infer(node$right_node, vars_list, info_env, function_registry)
  err <- check_operand_type(right_type, node, "right")
  if (!is.null(err)) return(err)
  common_type <- "logical"
  common_data_struct <- "scalar"
  t <- make_inferred_type(common_data_struct, common_type, info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}
infer_and_or_vector <- function(node, vars_list, info_env, function_registry) {
  left_type <- infer(node$left_node, vars_list, info_env, function_registry)
  err <- check_operand_type(left_type, node, "left")
  if (!is.null(err)) return(err)
  # TODO: the pattern in the next 3 lines is super common. --> possible to abstract it
  right_type <- infer(node$right_node, vars_list, info_env, function_registry)
  err <- check_operand_type(right_type, node, "right")
  if (!is.null(err)) return(err)
  common_type <- "logical"
  common_data_struct <- "vector"
  if ("matrix" %in% c(left_type$get_data_struct(), right_type$get_data_struct())) {
    common_data_struct <- "matrix"
  }
  if ("array" %in% c(left_type$get_data_struct(), right_type$get_data_struct())) {
    common_data_struct <- "array"
  }
  t <- make_inferred_type(common_data_struct, common_type, info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}
infer_num_int_log <- function(node, vars_list, info_env, function_registry) {
  inner_type <- infer(node$obj, vars_list, info_env, function_registry)
  err <- check_operand_type(inner_type, node, allow_collection = TRUE)
  if (!is.null(err)) return(err)
  base_type <- c(numeric = "double", integer = "integer", logical = "logical")[node$operator]
  t <- make_inferred_type("vector", base_type, info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}
# scalar reduction keeping the input base type (min, max)
infer_reduce_keep_type <- function(node, vars_list, info_env, function_registry) {
  inner <- infer(node$obj, vars_list, info_env, function_registry)
  err <- check_operand_type(inner, node)
  if (!is.null(err)) return(err)
  t <- make_inferred_type("scalar", inner$get_base_type(), info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}
# scalar reduction with a fixed base type (which.max/which.min -> integer, all/any -> logical)
infer_reduce_fixed_type <- function(base) {
  function(node, vars_list, info_env, function_registry) {
    inner <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inner, node)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("scalar", base, info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  }
}
# TODO: infer_whichi is supoer close to infer_reduce_fixed_type.
# actually one just has to use it with base == "integer"
infer_which <- function(node, vars_list, info_env, function_registry) {
  inner <- infer(node$obj, vars_list, info_env, function_registry)
  err <- check_operand_type(inner, node)
  if (!is.null(err)) return(err)
  t <- make_inferred_type("vector", "integer", info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}
# TODO: see above comment about infer_which
# sum keeps the type, except logical -> integer (R semantics); double stays double
infer_sum <- function(node, vars_list, info_env, function_registry) {
  inner <- infer(node$obj, vars_list, info_env, function_registry)
  err <- check_operand_type(inner, node)
  if (!is.null(err)) return(err)
  base_type <- if (inner$get_base_type() %in% c("double", "numeric")) "double" else "integer"
  t <- make_inferred_type("scalar", base_type, info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}

# TODO: see above
# cumsum: like sum but length-preserving (vector), logical -> integer
infer_cumsum <- function(node, vars_list, info_env, function_registry) {
  inner <- infer(node$obj, vars_list, info_env, function_registry)
  err <- check_operand_type(inner, node)
  if (!is.null(err)) return(err)
  base_type <- if (inner$get_base_type() %in% c("double", "numeric")) "double" else "integer"
  t <- make_inferred_type("vector", base_type, info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}

# TODO: see above
# colSums/rowSums/colMeans/rowMeans: matrix in, vector out, always double
infer_margin_reduce <- function(node, vars_list, info_env, function_registry) {
  inner <- infer(node$obj, vars_list, info_env, function_registry)
  err <- check_operand_type(inner, node)
  if (!is.null(err)) return(err)
  t <- make_inferred_type("vector", "double", info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}
# TODO: see above
# sort: vector out, base type kept; method string -> integer literal for etr::sort
sort_methods <- c(auto = 0L, shell = 1L, quick = 2L, radix = 3L)
infer_sort <- function(node, vars_list, info_env, function_registry) {
  types <- lapply(node$args, function(a) infer(a, vars_list, info_env, function_registry))
  inner <- types[[1]]
  err <- check_operand_type(inner, node)
  if (!is.null(err)) return(err)
  method <- node$args[[3L]]
  # NOTE: infer can run more than once; the second pass sees the converted literal
  already_converted <- inherits(method, "literal_node") && method$literal_type == "integer"
  if (!already_converted) {
    value <- if (inherits(method, "literal_node") && method$literal_type == "character") {
      remove_double_quotes(method$name)
    } else ""
    if (!(value %in% names(sort_methods))) {
      return(sprintf("sort: 'method' should be one of \"auto\", \"shell\", \"quick\", \"radix\" in: %s",
                     node$stringify()))
    }
    method$name <- paste0(sort_methods[[value]], "L")
    method$literal_type <- "integer"
  }
  t <- make_inferred_type("vector", inner$get_base_type(), info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}

# ifelse: result keeps test's data structure, base type = common type of yes/no
infer_ifelse <- function(node, vars_list, info_env, function_registry) {
  types <- lapply(node$args, function(a) infer(a, vars_list, info_env, function_registry))
  for (tp in types) {
    err <- check_operand_type(tp, node)
    if (!is.null(err)) return(err)
  }
  rank <- c(logical = 1L, integer = 2L, int = 2L, double = 3L, numeric = 3L)
  yb <- types[[2]]$get_base_type()
  nb <- types[[3]]$get_base_type()
  if (is.null(rank[[yb]]) || is.null(rank[[nb]])) {
    return(sprintf("ifelse expects numeric/logical yes and no arguments, in: %s", node$stringify()))
  }
  base_type <- if (rank[[yb]] >= rank[[nb]]) yb else nb
  if (base_type == "numeric") base_type <- "double"
  if (base_type == "int") base_type <- "integer"
  t <- make_inferred_type(types[[1]]$get_data_struct(), base_type, info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  return(t)
}

# Fill the registry
# ===================================================================================
function_registry_global$add(
  name = "type", num_args = 2, arg_names = c(NA, NA),
  infer_fct = function(node, vars_list, info_env, function_registry) { },
  check_fct = function(node, vars_types_list, info_env) {
    # Actually this is all be already tested before type inference. Thus, never called
    if (!(inherits(node$left_node, "variable_node") &&
      !(inherits(node$right_node, "variable_node")) || inherits(node$right_node, "binary_node"))) {
      node$error <- "the type function expects a variable as first argument and either a symbol or a function such as double or vec(double) respectivly"
    }
  },
  group = "binary_node", cpp_name = "type" # the removement of the type is handled in the node itself
)
function_registry_global$add(
  name = "=", num_args = 2, arg_names = c(NA, NA),
  infer_fct = function(node, vars_list, info_env, function_registry) {},
  check_fct = check_assignment, group = "binary_node", cpp_name = "=",
  valid_fn_context = TRUE
)
function_registry_global$add(
  name = "<-", num_args = 2, arg_names = c(NA, NA),
  infer_fct = function(node, vars_list, info_env, function_registry) {},
  check_fct = check_assignment, group = "binary_node", cpp_name = "=",
  valid_fn_context = TRUE
)
function_registry_global$add(
  name = "[", num_args = NA, arg_names = NA,
  infer_fct = infer_subsetting,
  check_fct = check_subsetting,
  group = "binary_node", cpp_name = "etr::subset"
)
function_registry_global$add(
  name = "at", num_args = NA, arg_names = NA,
  infer_fct = infer_subsetting,
  check_fct = check_subsetting,
  group = "binary_node", cpp_name = "etr::at"
)
function_registry_global$add(
  name = "[[", num_args = NA, arg_names = NA,
  infer_fct = infer_subsetting,
  check_fct = check_subsetting,
  group = "binary_node", cpp_name = "etr::at"
)
function_registry_global$add(
  name = "$", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_dollar,
  check_fct = mock,
  group = "binary_node", cpp_name = "."
)
function_registry_global$add(
  name = "for", num_args = 3, arg_names = c(NA, NA, NA),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    temp <- infer(node$seq, vars_list, info_env, function_registry)
    # node$seq: the for node stringifies to the C++ loop
    err <- check_operand_type(temp, node$seq, "sequence", allow_collection = TRUE)
    if (!is.null(err)) return(err)
    if (temp$get_data_struct() == "collection") {
      t <- temp$data_struct$element_type$clone()
      t$iterator <- TRUE
      t$type_decl <- TRUE
      t$fct_input <- FALSE
      t$error <- NULL
      node$i$internal_type <- t
      return(t)
    }
    if (identical(temp$get_data_struct(), "scalar")) {
      # for (i in <scalar>) runs the body once in R; wrap the seq in c() so the
      # generated range-for iterates a length-1 vector instead of failing to
      # compile on a non-iterable scalar.
      wrapped <- function_node$new()
      wrapped$operator <- "c"
      wrapped$context <- node$seq$context
      wrapped$args <- list(node$seq)
      node$seq <- wrapped
    }
    t <- make_inferred_type("scalar", temp$get_base_type(), info_env$r_fct, info_env$real_type)
    if (!inherits(t, "pre_type_node")) {
      return(sprintf("Found unexpected type in %s: ", node$stringify()))
    }
    t$iterator <- TRUE
    node$i$internal_type <- t
    return(t)
  },
  check_fct = mock,
  group = "for_node", cpp_name = "for"
)
function_registry_global$add(
  name = "while", num_args = 2, arg_names = c(NA, NA),
  infer_fct = function(node, vars_list, info_env, function_registry) {},
  check_fct = mock, # TODO: in while () --> where is checked that the expression in () is/can be converted to a bool?
  group = "while_node", cpp_name = "while"
)
function_registry_global$add(
  name = "repeat", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {},
  check_fct = mock,
  group = "repeat_node", cpp_name = "while"
)
function_registry_global$add(
  name = "next", num_args = 0, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {},
  check_fct = mock,
  group = "nullary_node", cpp_name = "continue"
)
function_registry_global$add(
  name = "break", num_args = 0, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {},
  check_fct = mock,
  group = "nullary_node", cpp_name = "break"
)
function_registry_global$add(
  name = "c", num_args = NA, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    types_of_args <- lapply(node$args, function(x) {
      temp <- infer(x, vars_list, info_env, function_registry)
      return(temp)
    })
    for (toa in types_of_args) {
      err <- check_operand_type(toa, node, allow_NA_NaN_Inf = TRUE)
      if (!is.null(err)) return(err)
    }
    types_of_args <- sapply(types_of_args, \(x) x$get_base_type())
    common_type <- "logical"
    if (any(types_of_args %in% c("int", "integer"))) {
      common_type <- "integer"
    }
    if (any(types_of_args %in% c("double", "numeric", "Inf", "NaN"))) {
      common_type <- "double"
    }
    t <- make_inferred_type("vector", common_type, info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (length(node$args) == 0) {
      # NOTE: might be possible. One could hard code that c() returns an empty numeric vector
      node$error <- "You cannot use c without any arguments"
    }
  },
  group = "function_node", cpp_name = "etr::c"
)
function_registry_global$add(
  name = ":", num_args = 2, arg_names = c(NA, NA),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    left_type <- infer(node$left_node, vars_list, info_env, function_registry)
    right_type <- infer(node$right_node, vars_list, info_env, function_registry)
    err <- check_operand_type(left_type, node, "left")
    if (!is.null(err)) return(err)
    err <- check_operand_type(right_type, node, "right")
    if (!is.null(err)) return(err)
    left_base_type <- left_type$get_base_type()
    right_base_type <- right_type$get_base_type()
    if (left_base_type == "logical") left_base_type <- "integer"
    if (right_base_type == "logical") right_base_type <- "integer"
    common_type <- "integer"
    data_struct <- "range"
    if (any(c(left_base_type, right_base_type) %in% c("double"))) {
      common_type <- "double"
      data_struct <- "vector"
    }
    t <- make_inferred_type(data_struct, common_type, info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
  group = "binary_node", cpp_name = "etr::colon"
)
function_registry_global$add(
  name = "seq_len", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inner <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inner, node)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("range", "integer", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_int(node$obj, vars_types_list) && !is_double(node$obj, vars_types_list)) {
      node$error <- "You can only call seq_len on variables of type integer or double"
    }
  },
 group = "unary_node", cpp_name = "etr::seq_len"
)
function_registry_global$add(
  name = "seq_along", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inner <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inner, node, allow_collection = TRUE)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("range", "integer", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
 group = "unary_node", cpp_name = "etr::seq_along"
)
function_registry_global$add(
  name = "rep", num_args = 2, arg_names = c(NA, NA),
  docu = "rep(x, times)  # times: a single integer (no `each`, no `length.out`)",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    left_type <- infer(node$left_node, vars_list, info_env, function_registry)
    right_type <- infer(node$right_node, vars_list, info_env, function_registry)
    err <- check_operand_type(left_type, node, "left", allow_collection = TRUE)
    if (!is.null(err)) return(err)
    err <- check_operand_type(right_type, node, "right", allow_collection = TRUE)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("vector", left_type$get_base_type(), info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
  group = "binary_node", cpp_name = "etr::rep"
)
function_registry_global$add(
  name = "sin", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::sin"
)
function_registry_global$add(
  name = "asin", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::asin"
)
function_registry_global$add(
  name = "sinh", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::sinh"
)
function_registry_global$add(
  name = "cos", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::cos"
)
function_registry_global$add(
  name = "acos", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::acos"
)
function_registry_global$add(
  name = "cosh", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::cosh"
)
function_registry_global$add(
  name = "tan", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::tan"
)
function_registry_global$add(
  name = "atan", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::atan"
)
function_registry_global$add(
  name = "tanh", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::tanh"
)
function_registry_global$add(
  name = "log", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::log"
)
function_registry_global$add(
  name = "sqrt", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::sqrt"
)
function_registry_global$add(
  # type-preserving like R's abs() (integer stays integer), unlike sin/cos/
  # sqrt/etc. which always promote to double -- infer_unary_minus already
  # has exactly that behavior (used by unary `-`), reused here.
  name = "abs", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_minus,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::abs"
)
function_registry_global$add(
  # like floor/ceiling/trunc: always double, derivative 0 almost everywhere
  name = "sign", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::sign"
)
function_registry_global$add(
  name = "exp", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock,
  group = "unary_node", cpp_name = "etr::exp"
)
# special functions of R's nmath; unary ones as in R's ?Special
special_unary_functions <- list(
  lgamma = c("etr::lgamma", "lgamma(x)\nNatural logarithm of the absolute value of the gamma function, like R's lgamma."),
  gamma = c("etr::gamma", "gamma(x)\nGamma function, like R's gamma."),
  digamma = c("etr::digamma_function", "digamma(x)\nFirst derivative of lgamma, like R's digamma."),
  trigamma = c("etr::trigamma_function", "trigamma(x)\nSecond derivative of lgamma, like R's trigamma."),
  lfactorial = c("etr::lfactorial", "lfactorial(x)\nlgamma(x + 1), like R's lfactorial."),
  factorial = c("etr::factorial", "factorial(x)\ngamma(x + 1), like R's factorial."),
  log1p = c("etr::log1p", "log1p(x)\nlog(1 + x), accurate also for small x."),
  expm1 = c("etr::expm1", "expm1(x)\nexp(x) - 1, accurate also for small x.")
)
for (special_name in names(special_unary_functions)) {
  function_registry_global$add(
    name = special_name, num_args = 1, arg_names = NA,
    docu = special_unary_functions[[special_name]][[2L]],
    infer_fct = infer_unary_math,
    check_fct = mock,
    group = "unary_node", cpp_name = special_unary_functions[[special_name]][[1L]]
  )
}
special_binary_functions <- list(
  beta = c("etr::beta_function", "beta(a, b)\nBeta function, like R's beta."),
  lbeta = c("etr::lbeta_function", "lbeta(a, b)\nNatural logarithm of the beta function, like R's lbeta."),
  choose = c("etr::choose_function",
             "choose(n, k)\nBinomial coefficient, like R's choose. k is rounded, so there is no derivative w.r.t. k."),
  lchoose = c("etr::lchoose_function",
              "lchoose(n, k)\nlog(abs(choose(n, k))), like R's lchoose. k is rounded, so there is no derivative w.r.t. k.")
)
for (special_name in names(special_binary_functions)) {
  function_registry_global$add(
    name = special_name, num_args = 2, arg_names = c(NA, NA),
    docu = special_binary_functions[[special_name]][[2L]],
    infer_fct = infer_binary_math,
    check_fct = mock,
    group = "binary_node", cpp_name = special_binary_functions[[special_name]][[1L]]
  )
}
rm(special_name)
function_registry_global$add(
  name = "^", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_binary_math,
  check_fct = mock,
  group = "binary_node", cpp_name = "etr::power"
)
function_registry_global$add(
  name = "+", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_binary_math,
  check_fct = mock,
  group = "binary_node", cpp_name = "+"
)
function_registry_global$add(
  name = "-", num_args = c(1, 2), arg_names = c(NA, NA),
  infer_fct = infer_minus,
  check_fct = mock,
  group = "binary_node", cpp_name = "-"
)
function_registry_global$add(
  name = "*", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_binary_math,
  check_fct = mock,
  group = "binary_node", cpp_name = "*"
)
function_registry_global$add(
  name = "%*%", num_args = 2, arg_names = c(NA, NA),
  docu = "a %*% b  # matrix / vector product",
  infer_fct = infer_binary_math,
  check_fct = mock,
  group = "binary_node", cpp_name = "etr::mat_mul"
)
function_registry_global$add(
  name = "/", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_binary_math,
  check_fct = mock,
  group = "binary_node", cpp_name = "/"
)
function_registry_global$add(
  name = "%%", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_binary_math,
  check_fct = mock,
  group = "binary_node", cpp_name = "%"
)
function_registry_global$add(
  name = "%/%", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_binary_math,
  check_fct = mock,
  group = "binary_node", cpp_name = "etr::idiv"
)
function_registry_global$add(
  name = "if", num_args = NA, arg_names = NA,
  infer_fct = function(node, vars_list, info_env) {},
  check_fct = mock, group = "if_node", cpp_name = "if"
)
function_registry_global$add(
  name = "{", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env) {},
  check_fct = mock, group = "block_node", cpp_name = "{"
)
function_registry_global$add(
  name = "(", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inner_type <- infer(node$obj, vars_list, info_env, function_registry)
    return(inner_type)
  },
  check_fct = mock, group = "unary_node", cpp_name = "("
)
function_registry_global$add(
  name = "==", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_comparison,
  check_fct = mock,
  group = "binary_node", cpp_name = "=="
)
function_registry_global$add(
  name = "!=", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_comparison,
  check_fct = mock,
  group = "binary_node", cpp_name = "!="
)
function_registry_global$add(
  name = ">", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_comparison,
  check_fct = mock,
  group = "binary_node", cpp_name = ">"
)
function_registry_global$add(
  name = ">=", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_comparison,
  check_fct = mock,
  group = "binary_node", cpp_name = ">="
)
function_registry_global$add(
  name = "<", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_comparison,
  check_fct = mock,
  group = "binary_node", cpp_name = "<"
)
function_registry_global$add(
  name = "<=", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_comparison,
  check_fct = mock,
  group = "binary_node", cpp_name = "<="
)
function_registry_global$add(
  name = "&&", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_and_or_scalar,
  check_fct = mock,
  group = "binary_node", cpp_name = "&&"
)
function_registry_global$add(
  name = "||", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_and_or_scalar,
  check_fct = mock,
  group = "binary_node", cpp_name = "||"
)
function_registry_global$add(
  name = "&", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_and_or_vector,
  check_fct = mock,
  group = "binary_node", cpp_name = "&"
)
function_registry_global$add(
  name = "|", num_args = 2, arg_names = c(NA, NA),
  infer_fct = infer_and_or_vector,
  check_fct = mock,
  group = "binary_node", cpp_name = "|"
)
function_registry_global$add(
  name = "print", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    return(sprintf("Found print within an expression: %s", node$stringify()))
  },
  check_fct = mock, group = "unary_node", cpp_name = "etr::print"
)
function_registry_global$add(
  name = "return", num_args = c(0, 1), arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {},
  check_fct = mock, group = "unary_node", cpp_name = "return"
)
function_registry_global$add(
  name = "vector", num_args = c(1, 2), arg_names = c("mode", "length"),
  docu = paste0(
    "vector(mode, length)  # mode: \"logical\" / \"integer\" / \"numeric\".\n",
    "For a new_type collection pass the type name as mode: ",
    "vector(\"MyType\", n) -> a length-n collection of MyType.\n",
    "For a layout (new_layout) pass its name: vector(\"State\") (length = number of names) ",
    "or vector(\"State\", n)"
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    left_type <- infer(node$args[[1]], vars_list, info_env, function_registry)
    err <- check_operand_type(left_type, node, "left", allow_collection = TRUE, allow_char = TRUE)
    if (!is.null(err)) return(err)
    mode_type <- node$args[[1]]$name |> remove_double_quotes()
    custom_type <- info_env$known_types[[mode_type]]
    if (inherits(custom_type, "layout_def") && custom_type$kind != "vector") {
      return(sprintf("vector(\"%s\"): %s is a %s layout, vector() only creates named vectors (new_layout)",
                     mode_type, mode_type, custom_type$kind))
    }
    if (!inherits(custom_type, "layout_def") && length(node$args) == 1L) {
      return("vector(mode, length) needs a length")
    }
    if (length(node$args) == 2L) {
      right_type <- infer(node$args[[2]], vars_list, info_env, function_registry)
      err <- check_operand_type(right_type, node, "right", allow_collection = TRUE)
      if (!is.null(err)) return(err)
    }
    if (inherits(custom_type, "layout_def")) {
      t <- make_inferred_type("vector", custom_type$base_type, info_env$r_fct, info_env$real_type)
      t$data_struct$layout <- custom_type
      node$internal_type <- t
      return(t)
    }
    if (!is.null(custom_type) && inherits(custom_type, "new_type_node")) {
      coll <- collection$new()
      coll$r_fct <- info_env$r_fct
      coll$real_type <- info_env$real_type
      coll$type <- mode_type
      coll$element_type <- custom_type
      t <- pre_type_node$new(iterator = FALSE, type_decl = TRUE, fct_input = FALSE, error = NULL)
      t$data_struct <- coll
      t$r_fct <- info_env$r_fct
      t$real_type <- info_env$real_type
      node$internal_type <- t
      return(t)
    }
    if (!(mode_type %in% c("numeric", "logical", "integer"))) {
      return(sprintf("Found invalid mode in vector: %s", mode_type))
    }
    if (mode_type == "numeric") mode_type <- "double"
    t <- make_inferred_type("vector", mode_type, info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_char(node$args[[1]], vars_types_list)) {
      node$error <- "mode of vector has to be of type character"
    }
    s <- remove_double_quotes(node$args[[1]]$name)
    custom_type <- info_env$known_types[[s]]
    is_custom_type <- inherits(custom_type, c("new_type_node", "layout_def"))
    if (!is_custom_type && !(s %in% c("logical", "integer", "numeric"))) {
      node$error <- sprintf("Found unallowed mode %s in vector", s)
    }
    if (length(node$args) == 2L &&
        !is_int(node$args[[2]], vars_types_list) && !is_num(node$args[[2]], vars_types_list)) {
      node$error <- "Found unallowed length type in vector"
    }
  },
  group = "function_node", cpp_name = "etr::vector"
)
function_registry_global$add(
  name = "numeric", num_args = 1, arg_names = NA,
  infer_fct = infer_num_int_log,
  check_fct = mock, group = "unary_node", cpp_name = "etr::numeric"
)
function_registry_global$add(
  name = "integer", num_args = 1, arg_names = NA,
  infer_fct = infer_num_int_log,
  check_fct = mock, group = "unary_node", cpp_name = "etr::integer"
)
function_registry_global$add(
  name = "logical", num_args = 1, arg_names = NA,
  infer_fct = infer_num_int_log,
  check_fct = mock, group = "unary_node", cpp_name = "etr::logical"
)
function_registry_global$add(
  name = "matrix", num_args = 3, arg_names = c("data", "nrow", "ncol"),
  docu = paste0(
    "matrix(data, nrow, ncol)  # all three arguments are required.\n",
    "Column-major fill like R; `byrow` is not supported."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    for (i in seq_along(all_types)) {
      err <- check_operand_type(all_types[[i]], node, allow_NA_NaN_Inf = i == 1L)
      if (!is.null(err)) return(err)
    }
    type_first_arg <- all_types[[1]]
    t <- make_inferred_type("matrix", type_first_arg$get_base_type(), info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_int(node$args[[2]], vars_types_list) && !is_num(node$args[[2]], vars_types_list)) {
      node$error <- "Found unallowed nrow type in matrix"
    }
    if (!is_int(node$args[[3]], vars_types_list) && !is_num(node$args[[3]], vars_types_list)) {
      node$error <- "Found unallowed ncol type in matrix"
    }
  },
 group = "function_node", cpp_name = "etr::matrix"
)
function_registry_global$add(
  name = "array", num_args = 2, arg_names = c(NA, NA),
  docu = "array(data, dim)  # both arguments required; dim: integer vector of extents",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    for (i in seq_along(all_types)) {
      err <- check_operand_type(all_types[[i]], node, allow_NA_NaN_Inf = i == 1L)
      if (!is.null(err)) return(err)
    }
    type_first_arg <- all_types[[1]]
    t <- make_inferred_type("array", type_first_arg$get_base_type(), info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
 group = "function_node", cpp_name = "etr::array"
)
function_registry_global$add(
  name = "length", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inferred_type <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inferred_type, node, allow_collection = TRUE)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("scalar", "integer", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    obj_internal_type <- node$obj$internal_type
    is_coll <- inherits(obj_internal_type, "pre_type_node") && obj_internal_type$get_data_struct() == "collection"
    if (!is_vec_mat_or_array_internal_type(node$obj, vars_types_list) && !is_coll) {
      node$error <- "You can only call length on variables of type array, matrix, vector or collection"
    }
  },
 group = "unary_node", cpp_name = "etr::length"
)
function_registry_global$add(
  name = "dim", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inferred_type <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inferred_type, node)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("vector", "integer", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_mat_internal_type(node$obj, vars_types_list) && !is_array_internal_type(node$obj, vars_types_list)) {
      node$error <- "You can only call dim on variables of type array or matrix"
    }
  },
 group = "unary_node", cpp_name = "etr::dim"
)
# TODO: nrow looks almost the same as dim. infer skalar vs vector
function_registry_global$add(
  name = "nrow", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inferred_type <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inferred_type, node)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("scalar", "integer", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_mat_internal_type(node$obj, vars_types_list) && !is_array_internal_type(node$obj, vars_types_list)) {
      node$error <- "You can only call nrow on variables of type array or matrix"
    }
  },
 group = "unary_node", cpp_name = "etr::nrow"
)
# TODO: ncol is the same as nrow
function_registry_global$add(
  name = "ncol", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inferred_type <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inferred_type, node)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("scalar", "integer", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_mat_internal_type(node$obj, vars_types_list) && !is_array_internal_type(node$obj, vars_types_list)) {
      node$error <- "You can only call ncol on variables of type array or matrix"
    }
  },
 group = "unary_node", cpp_name = "etr::ncol"
)
function_registry_global$add(
  name = "!", num_args = 1, arg_names = NA,
  infer_fct = infer_check_type,
  check_fct = mock,
 group = "unary_node", cpp_name = "!"
)
function_registry_global$add(
  name = "is.na", num_args = 1, arg_names = NA,
  infer_fct = infer_check_type,
  check_fct = mock,
 group = "unary_node", cpp_name = "etr::isNA"
)
function_registry_global$add(
  name = "is.nan", num_args = 1, arg_names = NA,
  infer_fct = infer_check_type,
  check_fct = mock,
 group = "unary_node", cpp_name = "etr::isNaN"
)
function_registry_global$add(
  name = "is.infinite", num_args = 1, arg_names = NA,
  infer_fct = infer_check_type,
  check_fct = mock,
 group = "unary_node", cpp_name = "etr::isInfinite"
)
function_registry_global$add(
  name = "is.finite", num_args = 1, arg_names = NA,
  infer_fct = infer_check_type,
  check_fct = mock,
 group = "unary_node", cpp_name = "etr::isFinite"
)
function_registry_global$add(
  name = "cmr", num_args = 3, arg_names = c(NA, NA, NA),
  docu = paste0(
    "cmr(point, x, y)  # Catmull-Rom spline interpolation, all three required.\n",
    "point: scalar; x, y: vectors of equal length >= 4 (x = independent, y = dependent)"
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    for (tp in all_types) {
      err <- check_operand_type(tp, node)
      if (!is.null(err)) return(err)
    }
    t <- make_inferred_type("scalar", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    types <- list()
    for (i in 1:3) {
      arg <- node$args[[i]]
      if (!inherits(arg, "variable_node")) {
        types[[i]] <- node$args[[i]]$internal_type
      } else {
        types[[i]] <- vars_types_list[[deparse(arg$name)]]
      }
    }
    for (i in seq_len(length(types))) {
      if (!inherits(types[[i]], "pre_type_node")) {
        node$error <- sprintf("Found unallowed type in: %s", node$stringify())
        return()
      }
    }
    if (types[[1]]$get_base_type() != "double") {
      node$error <- "The first argument of cmr has to have the base type double"
    }
    if (types[[2]]$get_base_type() != "double") {
      node$error <- "The second argument of cmr has to have the base type double"
    }
    if (types[[3]]$get_base_type() != "double") {
      node$error <- "The third argument of cmr has to have the base type double"
    }
    if (types[[2]]$get_data_struct() != "vector") {
      node$error <- "The second argument of cmr has to be a vector"
    }
    if (types[[3]]$get_data_struct() != "vector") {
      node$error <- "The third argument of cmr has to be a vector"
    }
  },
 group = "function_node", cpp_name = "etr::cmr", deriv_possible = TRUE
)

function_registry_global$add(
  name = "seed", num_args = 2, arg_names = c(NA, NA),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    return(sprintf("Found seed within an expression: %s", node$stringify()))
  },
  check_fct = function(node, vars_list, info_env) {
    if (info_env$real_type != "etr::Dual") {
      node$error <- "seed can be only used when derivative is set to forward"
    }
    left_type_node <- node$left_node$internal_type
    right_type_node <- node$right_node$internal_type
    err <- check_operand_type(left_type_node, node, "left", allow_collection = TRUE)
    if (!is.null(err)) { node$error <- err; return() }
    err <- check_operand_type(right_type_node, node, "right", allow_collection = TRUE)
    if (!is.null(err)) { node$error <- err; return() }
    if (!(left_type_node$get_base_type() %in% c("int", "integer", "double"))) {
      node$error <- "The first argument of seed has to have the base type double"
    }
    if (!(right_type_node$get_base_type() %in% c("int", "integer", "double"))) {
      node$error <- "The second argument of seed has to have the base type integer or double"
    }
    if (inherits(node$left_node, c("binary_node", "function_node")) && node$left_node$operator %in% c("[", "[[", "at")) {
      node$error <- "The first argument of seed cannot be a subsetting result -- pass the whole array and an index instead, e.g. seed(x, 1L)"
    }
    root_var <- find_var_lhs(node$left_node)
    if (!is.null(root_var) && root_var != "") {
      root_type <- vars_list[[root_var]]
      if (inherits(root_type, c("pre_type_node", "new_type_node")) && isTRUE(root_type$get_iterator())) {
        node$error <- "You cannot seed an index variable"
      }
      if (inherits(root_type, c("pre_type_node", "new_type_node")) && root_type$get_const_or_mut() == "const") {
        node$error <- "You cannot seed a constant variable"
      }
    }
  },
 group = "binary_node", cpp_name = "etr::seed"
)
function_registry_global$add(
  name = "unseed", num_args = 2, arg_names = c(NA, NA),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    return(sprintf("Found unseed within an expression: %s", node$stringify()))
  },
  check_fct = function(node, vars_list, info_env) {
    if (info_env$real_type != "etr::Dual") {
      node$error <- "unseed can be only used when derivative is set to forward"
    }
    left_type_node <- node$left_node$internal_type
    right_type_node <- node$right_node$internal_type
    err <- check_operand_type(left_type_node, node, "left", allow_collection = TRUE)
    if (!is.null(err)) { node$error <- err; return() }
    err <- check_operand_type(right_type_node, node, "right", allow_collection = TRUE)
    if (!is.null(err)) { node$error <- err; return() }
    if (!(left_type_node$get_base_type() %in% c("int", "integer", "double"))) {
      node$error <- "The first argument of unseed has to have the base type double"
    }
    if (!(right_type_node$get_base_type() %in% c("int", "integer", "double"))) {
      node$error <- "The second argument of unseed has to have the base type integer or double"
    }
    if (inherits(node$left_node, c("binary_node", "function_node")) && node$left_node$operator %in% c("[", "[[", "at")) {
      node$error <- "The first argument of unseed cannot be a subsetting result -- pass the whole array and an index instead, e.g. unseed(x, 1L)"
    }
    root_var <- find_var_lhs(node$left_node)
    if (!is.null(root_var) && root_var != "") {
      root_type <- vars_list[[root_var]]
      if (inherits(root_type, c("pre_type_node", "new_type_node")) && isTRUE(root_type$get_iterator())) {
        node$error <- "You cannot unseed an index variable"
      }
      if (inherits(root_type, c("pre_type_node", "new_type_node")) && root_type$get_const_or_mut() == "const") {
        node$error <- "You cannot unseed a constant variable"
      }
    }
  },
 group = "binary_node", cpp_name = "etr::unseed"
)
function_registry_global$add(
  name = "get_dot", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inner <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inner, node, allow_collection = TRUE)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("vector", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_list, info_env) {
    if (info_env$real_type != "etr::Dual") {
      node$error <- "get_dot can be only used when derivative is set to forward"
    }
    type <- node$obj$internal_type
    if (!inherits(type, "pre_type_node")) return()
    if (type$get_base_type() != "double") {
      node$error <- "The argument of get_dot has to have the base type double"
    }
  },
 group = "unary_node", cpp_name = "etr::get_dot"
)
function_registry_global$add(
  name = "deriv", num_args = 2, arg_names = c(NA, NA),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    left_type_node <- infer(node$left_node, vars_list, info_env, function_registry)
    right_type_node <- infer(node$right_node, vars_list, info_env, function_registry)
    err <- check_operand_type(left_type_node, node, "left", allow_collection = TRUE)
    if (!is.null(err)) return(err)
    err <- check_operand_type(right_type_node, node, "right", allow_collection = TRUE)
    if (!is.null(err)) return(err)
    lds <- left_type_node$get_data_struct()
    rds <- right_type_node$get_data_struct()
    ds <- "scalar"
    if (lds != "scalar" && rds == "scalar") {
      ds <- "vector"
    }
    if (rds != "scalar" && lds == "scalar") {
      ds <- "vector"
    }
    if (lds != "scalar" && rds != "scalar") {
      ds <- "matrix"
    }
    t <- make_inferred_type(ds, "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_list, info_env) {
    if (info_env$real_type != "etr::ReverseDouble") {
      node$error <- "deriv can be only used when derivative is set to reverse"
    }
    left_type_node <- node$left_node$internal_type
    right_type_node <- node$right_node$internal_type
    if (!inherits(left_type_node, "pre_type_node") || !inherits(right_type_node, "pre_type_node")) return()
    if (left_type_node$get_base_type() != "double") {
      node$error <- "The first argument of deriv has to have the base type double"
    }
    if (right_type_node$get_base_type() != "double") {
      node$error <- "The second argument of deriv has to have the base type integer or double"
    }
  },
 group = "binary_node", cpp_name = "etr::deriv"
)
function_registry_global$add(
  name = "t", num_args = 1, arg_names = NA,
  docu = "t(x)  # x: matrix",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inner <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inner, node)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("matrix", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_mat_internal_type(node$obj, vars_types_list)) {
      node$error <- "You can only call t on a matrix"
    }
  },
 group = "unary_node", cpp_name = "etr::transpose"
)
function_registry_global$add(
  name = "chol", num_args = 1, arg_names = NA,
  docu = "chol(x)  # x: symmetric positive-definite matrix -> upper triangular factor",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inner <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inner, node)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("matrix", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_mat_internal_type(node$obj, vars_types_list)) {
      node$error <- "You can only call chol on a matrix"
    }
  },
  group = "unary_node", cpp_name = "etr::chol"
)
function_registry_global$add(
  name = "crossprod", num_args = 1, arg_names = NA,
  docu = "crossprod(x)  # one argument only -> t(x) %*% x (use t(a) %*% b for the two-matrix form)",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inner <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inner, node)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("matrix", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_mat_internal_type(node$obj, vars_types_list)) {
      node$error <- "You can only call crossprod on a matrix"
    }
  },
  group = "unary_node", cpp_name = "etr::crossprod"
)
function_registry_global$add(
  name = "tcrossprod", num_args = 1, arg_names = NA,
  docu = "tcrossprod(x)  # one argument only -> x %*% t(x)",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inner <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inner, node)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("matrix", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_mat_internal_type(node$obj, vars_types_list)) {
      node$error <- "You can only call tcrossprod on a matrix"
    }
  },
  group = "unary_node", cpp_name = "etr::tcrossprod"
)
function_registry_global$add(
  name = "det", num_args = 1, arg_names = NA,
  docu = "det(x)  # x: square matrix -> scalar determinant",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inner <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inner, node)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("scalar", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_mat_internal_type(node$obj, vars_types_list)) {
      node$error <- "You can only call det on a matrix"
    }
  },
  group = "unary_node", cpp_name = "etr::determinant"
)
function_registry_global$add(
  name = "diag", num_args = c(1L, 3L), arg_names = c("x", "nrow", "ncol"),
  docu = paste0(
    "diag(x)              # x scalar -> x-by-x identity; x vector -> square matrix with x on the diagonal.\n",
    "diag(x, nrow, ncol)  # builds an nrow-by-ncol matrix with x (recycled) on the diagonal.\n",
    "To read the diagonal out of a matrix use get_diag(m)."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    for (tp in all_types) {
      err <- check_operand_type(tp, node)
      if (!is.null(err)) return(err)
    }
    # 1-arg diag(x): x is a size (scalar) or the diagonal values (vector).
    # diag() never *reads* a diagonal -- that is get_diag().
    if (length(all_types) == 1L &&
        all_types[[1]]$get_data_struct() %in% c("matrix", "mat", "array")) {
      return("diag(x) builds a matrix from a scalar or vector; to read the diagonal of a matrix use get_diag(m)")
    }
    t <- make_inferred_type("matrix", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
 group = "function_node", cpp_name = "etr::diag"
)
function_registry_global$add(
  name = "get_diag", num_args = 1, arg_names = NA,
  docu = "get_diag(x)  # x: matrix -> its diagonal as a vector",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inner <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inner, node)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("vector", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_mat_internal_type(node$obj, vars_types_list)) {
      node$error <- "You can only call get_diag on a matrix"
    }
  },
  group = "unary_node", cpp_name = "etr::get_diag"
)
function_registry_global$add(
  name = "max", num_args = 1, arg_names = NA,
  infer_fct = infer_reduce_keep_type,
  check_fct = mock, group = "unary_node", cpp_name = "etr::max"
)
function_registry_global$add(
  name = "min", num_args = 1, arg_names = NA,
  infer_fct = infer_reduce_keep_type,
  check_fct = mock, group = "unary_node", cpp_name = "etr::min"
)
function_registry_global$add(
  name = "which.max", num_args = 1, arg_names = NA,
  infer_fct = infer_reduce_fixed_type("integer"),
  check_fct = mock, group = "unary_node", cpp_name = "etr::which_max"
)
function_registry_global$add(
  name = "which.min", num_args = 1, arg_names = NA,
  infer_fct = infer_reduce_fixed_type("integer"),
  check_fct = mock, group = "unary_node", cpp_name = "etr::which_min"
)
function_registry_global$add(
  name = "which", num_args = 1, arg_names = NA,
  infer_fct = infer_which,
  check_fct = mock, group = "unary_node", cpp_name = "etr::which"
)
function_registry_global$add(
  name = "all", num_args = 1, arg_names = NA,
  infer_fct = infer_reduce_fixed_type("logical"),
  check_fct = mock, group = "unary_node", cpp_name = "etr::all"
)
function_registry_global$add(
  name = "any", num_args = 1, arg_names = NA,
  infer_fct = infer_reduce_fixed_type("logical"),
  check_fct = mock, group = "unary_node", cpp_name = "etr::any"
)
function_registry_global$add(
  name = "stop", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    return(sprintf("Found stop within an expression: %s", node$stringify()))
  },
  check_fct = function(node, vars_types_list, info_env) {
    if (!is_char(node$obj, vars_types_list)) {
      node$error <- "You can only use characters as an argument to stop"
    }
  }, group = "unary_node", cpp_name = "etr::stop"
)
function_registry_global$add(
  name = "rev", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    data_type <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(data_type, node)
    if (!is.null(err)) return(err)
    t <- make_inferred_type("vector", data_type$get_base_type(), info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock, group = "unary_node", cpp_name = "etr::rev"
)
function_registry_global$add(
  name = "as.numeric", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inferred_type <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inferred_type, node, allow_NA_NaN_Inf = TRUE)
    if (!is.null(err)) return(err)
    t <- make_inferred_type(inferred_type$get_data_struct(), "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock, group = "unary_node", cpp_name = "etr::as_numeric"
)
function_registry_global$add(
  name = "as.integer", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inferred_type <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inferred_type, node, allow_NA_NaN_Inf = TRUE)
    if (!is.null(err)) return(err)
    t <- make_inferred_type(inferred_type$get_data_struct(), "integer", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock, group = "unary_node", cpp_name = "etr::as_integer"
)
function_registry_global$add(
  name = "as.logical", num_args = 1, arg_names = NA,
  infer_fct = function(node, vars_list, info_env, function_registry) {
    inferred_type <- infer(node$obj, vars_list, info_env, function_registry)
    err <- check_operand_type(inferred_type, node, allow_NA_NaN_Inf = TRUE)
    if (!is.null(err)) return(err)
    t <- make_inferred_type(inferred_type$get_data_struct(), "logical", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock, group = "unary_node", cpp_name = "etr::as_logical"
)
function_registry_global$add(
  name = "rbind", num_args = NA, arg_names = NA,
  docu = "rbind(...)  # any number of vectors / matrices, stacked by row",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    types_of_args <- lapply(node$args, function(x) {
      temp <- infer(x, vars_list, info_env, function_registry)
      return(temp)
    })
    for (tp in types_of_args) {
      err <- check_operand_type(tp, node, allow_NA_NaN_Inf = TRUE)
      if (!is.null(err)) return(err)
    }
    types_of_args <- sapply(types_of_args, \(x) x$get_base_type())
    common_type <- "logical"
    if (any(types_of_args %in% c("int", "integer"))) {
      common_type <- "integer"
    }
    if (any(types_of_args %in% c("double", "numeric"))) {
      common_type <- "double"
    }
    t <- make_inferred_type("matrix", common_type, info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::rbind"
)
function_registry_global$add(
  name = "cbind", num_args = NA, arg_names = NA,
  docu = "cbind(...)  # any number of vectors / matrices, stacked by column",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    types_of_args <- lapply(node$args, function(x) {
      temp <- infer(x, vars_list, info_env, function_registry)
      return(temp)
    })
    for (tp in types_of_args) {
      err <- check_operand_type(tp, node, allow_NA_NaN_Inf = TRUE)
      if (!is.null(err)) return(err)
    }
    types_of_args <- sapply(types_of_args, \(x) x$get_base_type())
    common_type <- "logical"
    if (any(types_of_args %in% c("int", "integer"))) {
      common_type <- "integer"
    }
    if (any(types_of_args %in% c("double", "numeric"))) {
      common_type <- "double"
    }
    t <- make_inferred_type("matrix", common_type, info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::cbind"
)
function_registry_global$add(
  name = "floor", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock, group = "unary_node", cpp_name = "etr::floor"
)
function_registry_global$add(
  name = "ceiling", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock, group = "unary_node", cpp_name = "etr::ceiling"
)
function_registry_global$add(
  name = "trunc", num_args = 1, arg_names = NA,
  infer_fct = infer_unary_math,
  check_fct = mock, group = "unary_node", cpp_name = "etr::trunc"
)
function_registry_global$add(
  # round(x) only (no digits); R's ties-to-even rule; always double, derivative 0 a.e.
  name = "round", num_args = 1, arg_names = NA,
  docu = "round(x)  # one argument; the `digits` argument is not supported",
  infer_fct = infer_unary_math,
  check_fct = mock, group = "unary_node", cpp_name = "etr::round"
)
function_registry_global$add(
  name = "sum", num_args = 1, arg_names = NA,
  docu = "sum(x)  # one argument; `na.rm` is not supported",
  infer_fct = infer_sum,
  check_fct = mock, group = "unary_node", cpp_name = "etr::sum"
)
function_registry_global$add(
  name = "prod", num_args = 1, arg_names = NA,
  infer_fct = infer_reduce_fixed_type("double"),
  check_fct = mock, group = "unary_node", cpp_name = "etr::prod"
)
function_registry_global$add(
  # always double, even for integer input (R semantics); NA propagates
  name = "mean", num_args = 1, arg_names = NA,
  docu = "mean(x)  # one argument; `na.rm` / `trim` are not supported",
  infer_fct = infer_reduce_fixed_type("double"),
  check_fct = mock, group = "unary_node", cpp_name = "etr::mean"
)
function_registry_global$add(
  name = "cumsum", num_args = 1, arg_names = NA,
  infer_fct = infer_cumsum,
  check_fct = mock, group = "unary_node", cpp_name = "etr::cumsum"
)
function_registry_global$add(
  name = "colSums", num_args = 1, arg_names = NA,
  infer_fct = infer_margin_reduce,
  check_fct = check_matrix_arg, group = "unary_node", cpp_name = "etr::colSums"
)
function_registry_global$add(
  name = "rowSums", num_args = 1, arg_names = NA,
  infer_fct = infer_margin_reduce,
  check_fct = check_matrix_arg, group = "unary_node", cpp_name = "etr::rowSums"
)
function_registry_global$add(
  name = "colMeans", num_args = 1, arg_names = NA,
  infer_fct = infer_margin_reduce,
  check_fct = check_matrix_arg, group = "unary_node", cpp_name = "etr::colMeans"
)
function_registry_global$add(
  name = "rowMeans", num_args = 1, arg_names = NA,
  infer_fct = infer_margin_reduce,
  check_fct = check_matrix_arg, group = "unary_node", cpp_name = "etr::rowMeans"
)
function_registry_global$add(
  # drops NA like R (na.last = NA); no AD -- only plain double translations
  name = "sort", num_args = 3, arg_names = c(NA, NA, NA),
  defaults = list(decreasing = FALSE, method = "auto"),
  docu = paste0(
    "sort(x, decreasing = FALSE, method = c(\"auto\", \"shell\", \"quick\", \"radix\"))\n",
    "NAs and NaNs are dropped; base type is kept. ",
    "auto: insertion sort below 64 elements, radix otherwise."
  ),
  infer_fct = infer_sort,
  check_fct = mock,
  group = "function_node", cpp_name = "etr::sort", deriv_possible = FALSE
)
function_registry_global$add(
  # no recycling: yes/no must be a scalar or exactly length(test)
  name = "ifelse", num_args = 3, arg_names = c(NA, NA, NA),
  docu = "ifelse(test, yes, no)  # yes/no must be a scalar or length(test)",
  infer_fct = infer_ifelse,
  check_fct = mock,
  group = "function_node", cpp_name = "etr::ifelse"
)

function_registry_global$add(
  name = "solve", num_args = c(1, 2), arg_names = c(NA, NA),
  docu = paste0(
    "solve(a)      # inverse of square matrix a\n",
    "solve(a, b)   # solution x of a %*% x = b"
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    for (tp in all_types) {
      err <- check_operand_type(tp, node)
      if (!is.null(err)) return(err)
    }
    ds <- ""
    if (length(node$args) == 1L) {
      ds <- "matrix" # solve(A)
    } else if (length(node$args) == 2L) {
      ds <- all_types[[2L]]$get_data_struct() # solve(A, x) returns vector if x is vector. If x is matrix result is also a matrix
    }
    t <- make_inferred_type(ds, "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
 group = "function_node", cpp_name = "etr::solve"
)
function_registry_global$add(
  name = "backsolve", num_args = 2, arg_names = c(NA, NA),
  docu = "backsolve(r, x)  # both required; r: upper-triangular matrix -> solves r %*% b = x",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    for (tp in all_types) {
      err <- check_operand_type(tp, node)
      if (!is.null(err)) return(err)
    }
    t <- make_inferred_type(all_types[[2L]]$get_data_struct(), "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
 group = "function_node", cpp_name = "etr::backsolve"
)
function_registry_global$add(
  name = "forwardsolve", num_args = 2, arg_names = c(NA, NA),
  docu = "forwardsolve(l, x)  # both required; l: lower-triangular matrix -> solves l %*% b = x",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    for (tp in all_types) {
      err <- check_operand_type(tp, node)
      if (!is.null(err)) return(err)
    }
    t <- make_inferred_type(all_types[[2L]]$get_data_struct(), "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
 group = "function_node", cpp_name = "etr::forwardsolve"
)
function_registry_global$add(
  name = "uniroot", num_args = c(4, 5), arg_names = c(NA, NA, NA, NA, NA),
  docu = paste0(
    "uniroot(f, interval, tol, maxiter[, data])\n",
    "f: fn() taking one double and returning a double; interval: length-2 vector.\n",
    "data is optional and must be a new_type struct -- when given, f takes a second ",
    "argument of that type.\n",
    "Returns a struct with $root, $f_root, $iter, $estim_prec."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    if (!(length(all_types) %in% c(4L, 5L))) {
      return("uniroot expects 4 or 5 arguments")
    }
    if (!inherits(all_types[[1L]], "fn_node")) {
      return("The first argument to uniroot has to be a function")
    }
    if (!inherits(all_types[[2L]], "pre_type_node")) {
      return("Found unexpected second type of argument 2 to uniroot")
    } else {
      if (all_types[[2L]]$get_data_struct() != "vector") {
        return("The second argument to uniroot has to be a vector")
      }
      if (all_types[[2L]]$get_base_type() != "double") {
        return("The second argument to uniroot has to be a vector containing doubles")
      }
    }
    tol_ok <- inherits(all_types[[3L]], "pre_type_node") &&
      all_types[[3L]]$get_data_struct() == "scalar" &&
      all_types[[3L]]$get_base_type() == "double"
    if (!tol_ok) {
      return("The third argument (tol) to uniroot has to be a scalar double")
    }
    maxiter_ok <- inherits(all_types[[4L]], "pre_type_node") &&
      all_types[[4L]]$get_data_struct() == "scalar" &&
      all_types[[4L]]$get_base_type() %in% c("double", "integer", "int")
    if (!maxiter_ok) {
      return("The fourth argument (maxiter) to uniroot has to be a scalar integer or double")
    }
    if (length(node$args) == 5L) {
      extra_type <- all_types[[5L]]
      if (inherits(extra_type, "fn_node")) {
        return("The fifth argument to uniroot (extra data passed to the function) cannot itself be a function")
      }
      if (inherits(extra_type, "pre_type_node") && extra_type$get_base_type() == "character") {
        return("The fifth argument to uniroot (extra data passed to the function) cannot be a character/string")
      }
    }
    if (is.null(info_env$known_types[["uniroot_result"]])) {
      return("Did not found uniroot_result type which is required as return type for uniroot")
    }
    return(info_env$known_types[["uniroot_result"]])
  },
  check_fct = function(node, vars_types_list, info_env) {
    # inline fn: the arg is the fn_node itself; named fn: infer() cached it as internal_type
    f <- node$args[[1L]]
    if (!inherits(f, "fn_node")) f <- f$internal_type
    if (!inherits(f, "fn_node")) return()
    args_to_f <- f$args_f
    ret_from_f <- f$return_type
    has_extra <- length(node$args) == 5L
    expected_n_args <- if (has_extra) 2L else 1L
    if (length(args_to_f) != expected_n_args) {
      node$error <- sprintf(
        "the function passed to uniroot has to accept exactly %d argument%s%s",
        expected_n_args, if (expected_n_args == 1L) "" else "s",
        if (has_extra) " (the value being solved for, then the extra data argument)" else ""
      )
    } else if (inherits(args_to_f[[1L]], "pre_type_node")) {
      atf <- args_to_f[[1L]]
      if (atf$get_base_type() != "double") {
        node$error <- "the function passed to uniroot has to accept an argument of type double"
      }
      if (atf$get_data_struct() != "scalar") {
        node$error <- "the function passed to uniroot has to accept an argument of type scalar"
      }
    }
    if (!inherits(ret_from_f, "pre_type_node")) {
      node$error <- "the function passed to uniroot has to return a scalar double"
    } else {
      if (ret_from_f$get_base_type() != "double") {
        node$error <- "the function passed to uniroot has to return an argument of type double"
      }
      if (ret_from_f$get_data_struct() != "scalar") {
        node$error <- "the function passed to uniroot has to return an argument of type scalar"
      }
    }

    if (length(args_to_f) == 2L) {
      compare_types_passed_to_fn(node, args_to_f[[2L]], node$args[[5L]]$internal_type)
    }
  },
 group = "function_node", cpp_name = "etr::uniroot", valid_fn_context = TRUE
)
# optional jac argument of cvode / ida. kinds per jac argument: scalar
# (double), vec / mat (borrowed double), params (same type as the solver's)
check_solver_jac <- function(node, solver, jac_pos, params_pos, kinds) {
  jac <- node$args[[jac_pos]]
  if (!inherits(jac, "fn_node")) jac <- jac$internal_type
  if (!inherits(jac, "fn_node")) return()
  args_to_jac <- jac$args_f
  if (length(args_to_jac) != length(kinds)) {
    node$error <- sprintf(
      "the jac function passed to %s has to accept exactly %d arguments (%s)",
      solver, length(kinds), paste(names(kinds), collapse = ", ")
    )
    return()
  }
  expected <- c(
    scalar = "a scalar double",
    vec = "borrow_vec(double) (it views the solver's memory)",
    mat = "borrow_mat(double) (it views the solver's memory)"
  )
  for (i in seq_along(kinds)) {
    ai <- args_to_jac[[i]]
    kind <- kinds[[i]]
    if (kind == "params") {
      compare_types_passed_to_fn(node, ai, node$args[[params_pos]]$internal_type)
      next
    }
    if (!inherits(ai, "pre_type_node")) next
    ok <- ai$get_base_type() == "double" && switch(kind,
      scalar = ai$get_data_struct() == "scalar",
      vec = ai$get_data_struct_verbose() %in% c("borrow_vec", "borrow_vector"),
      mat = ai$get_data_struct_verbose() %in% c("borrow_mat", "borrow_matrix")
    )
    if (!ok) {
      node$error <- sprintf("%s: jac argument %s has to be %s", solver, names(kinds)[[i]], expected[[kind]])
      return()
    }
  }
  ret <- jac$return_type
  if (inherits(ret, "pre_type_node") && ret$get_base_type() != "void") {
    node$error <- sprintf("the jac function passed to %s must not return a value (it writes J in place)", solver)
  }
}
# cvode_options() / ida_options(): constructors of the predefined option structs
is_scalar_of <- function(t, base_types) {
  inherits(t, "pre_type_node") && t$get_data_struct() == "scalar" &&
    t$get_base_type() %in% base_types
}
linear_solvers <- c(sundials = 1L, lapack = 2L)
# codes as etr::sensitivity_* in a2a_sundials.hpp
sensitivity_modes <- c(auto = 0L, forward = 1L, adjoint = 2L)
# option kinds given as a string literal, converted to an integer code
string_option_codes <- list(solver = linear_solvers, sensitivity = sensitivity_modes)
infer_solver_options <- function(node, vars_list, info_env, function_registry, type_name, kinds) {
  # infer runs more than once; a successful earlier pass already converted the strings
  converted <- is_options_type(node$internal_type, type_name)
  i_strings <- which(kinds %in% names(string_option_codes))
  string_kinds <- kinds[i_strings]
  if (converted) kinds[i_strings] <- "int"
  all_types <- lapply(node$args, function(arg) {
    infer(arg, vars_list, info_env, function_registry)
  })
  numeric_types <- c("double", "integer", "int")
  for (i in seq_along(kinds)) {
    ok <- switch(kinds[[i]],
      double = is_scalar_of(all_types[[i]], numeric_types),
      int = is_scalar_of(all_types[[i]], numeric_types),
      logical = is_scalar_of(all_types[[i]], c("logical", "bool", numeric_types)),
      TRUE
    )
    if (!ok) {
      return(sprintf("%s: %s has to be a scalar %s", type_name, names(kinds)[[i]], kinds[[i]]))
    }
  }
  # NOTE: converted last, so a failing pass leaves the strings for the next one
  if (!converted) {
    for (k in seq_along(i_strings)) {
      i <- i_strings[[k]]
      codes <- string_option_codes[[string_kinds[[k]]]]
      arg <- node$args[[i]]
      value <- if (inherits(arg, "literal_node") && arg$literal_type == "character") {
        remove_double_quotes(arg$name)
      } else ""
      if (!(value %in% names(codes))) {
        return(sprintf("%s: %s has to be %s", type_name, names(kinds)[[i]],
                       paste0("\"", names(codes), "\"", collapse = " or ")))
      }
    }
    for (k in seq_along(i_strings)) {
      arg <- node$args[[i_strings[[k]]]]
      codes <- string_option_codes[[string_kinds[[k]]]]
      arg$name <- paste0(codes[[remove_double_quotes(arg$name)]], "L")
      arg$literal_type <- "integer"
    }
  }
  t <- info_env$known_types[[type_name]]
  if (is.null(t)) return(sprintf("Did not find the predefined type %s", type_name))
  node$internal_type <- t
  t
}
is_options_type <- function(t, type_name) {
  inherits(t, "new_type_node") && identical(t$name, type_name)
}
# NOTE: c(0.7) yields a temporary (RBufferTrait): only a const ref binds to it,
# and that converting constructor fails at runtime ("Constructor not supported")
check_solver_params_variable <- function(node, t, solver, pos) {
  if (inherits(t, "pre_type_node") && t$get_data_struct() %in% c("vector", "matrix", "array") &&
      !inherits(node$args[[pos]], "variable_node")) {
    return(sprintf("%s: params (argument %d) has to be a variable, e.g. p <- c(0.7) and then pass p",
                   solver, pos))
  }
  NULL
}
cvode_option_kinds <- c(reltol = "double", abstol = "double", stiff = "logical",
                        max_steps = "int", stats = "logical", linear_solver = "solver",
                        sensitivity = "sensitivity")
function_registry_global$add(
  name = "cvode_options", num_args = 7, arg_names = names(cvode_option_kinds),
  defaults = list(reltol = 1e-6, abstol = 1e-6, stiff = TRUE, max_steps = 1000000L, stats = FALSE,
                  linear_solver = "sundials", sensitivity = "auto"),
  docu = paste0(
    "cvode_options(reltol = 1e-6, abstol = 1e-6, stiff = TRUE, max_steps = 1000000L, stats = FALSE, ",
    "linear_solver = \"sundials\", sensitivity = \"auto\")\n",
    "Options for cvode; every argument is optional. stiff: TRUE -> BDF with Newton iteration, ",
    "FALSE -> ADAMS with fixed-point iteration (no Jacobian, jac is not used). ",
    "max_steps: maximum number of steps per output interval. stats: print solver statistics. ",
    "linear_solver (stiff = TRUE): \"sundials\" (dense LU of SUNDIALS) or \"lapack\" ",
    "(faster for large systems; with OpenBLAS it does not run in parallel inside pmap). ",
    "sensitivity (gradient() / reverse mode through cvode): \"forward\" (forward sensitivities, ",
    "cost grows with the number of inputs), \"adjoint\" (one backward solve), \"auto\" ",
    "(forward up to 20 inputs y0/params that depend on x, adjoint above)."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_solver_options(node, vars_list, info_env, function_registry, "cvode_options", cvode_option_kinds)
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::cvode_options", deriv_possible = TRUE
)
ida_option_kinds <- c(reltol = "double", abstol = "double", max_steps = "int", stats = "logical",
                      linear_solver = "solver", sensitivity = "sensitivity")
function_registry_global$add(
  name = "ida_options", num_args = 6, arg_names = names(ida_option_kinds),
  defaults = list(reltol = 1e-6, abstol = 1e-6, max_steps = 1000000L, stats = FALSE,
                  linear_solver = "sundials", sensitivity = "auto"),
  docu = paste0(
    "ida_options(reltol = 1e-6, abstol = 1e-6, max_steps = 1000000L, stats = FALSE, ",
    "linear_solver = \"sundials\", sensitivity = \"auto\")\n",
    "Options for ida; every argument is optional. ",
    "max_steps: maximum number of steps per output interval. stats: print solver statistics. ",
    "linear_solver: \"sundials\" (dense LU of SUNDIALS) or \"lapack\" ",
    "(faster for large systems; with OpenBLAS it does not run in parallel inside pmap). ",
    "sensitivity (gradient() / reverse mode through ida): \"forward\" (forward sensitivities, ",
    "cost grows with the number of inputs), \"adjoint\" (one backward solve; ",
    "algebraic variables must not appear with yp), \"auto\" ",
    "(forward up to 20 inputs y0/params that depend on x, adjoint above)."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_solver_options(node, vars_list, info_env, function_registry, "ida_options", ida_option_kinds)
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::ida_options", deriv_possible = TRUE
)
# mersenne_twister() / normal() / uniform(): constructors of the predefined random types
infer_random_constructor <- function(node, vars_list, info_env, function_registry, type_name, kinds) {
  all_types <- lapply(node$args, function(arg) {
    infer(arg, vars_list, info_env, function_registry)
  })
  for (i in seq_along(kinds)) {
    if (is.character(all_types[[i]])) return(all_types[[i]])
    ok <- switch(kinds[[i]],
      double = is_scalar_of(all_types[[i]], c("double", "integer", "int")),
      mersenne_twister = is_options_type(all_types[[i]], "mersenne_twister")
    )
    if (!ok) {
      what <- if (kinds[[i]] == "mersenne_twister") "created by mersenne_twister()" else "a scalar double"
      return(sprintf("%s: %s has to be %s", type_name, names(kinds)[[i]], what))
    }
  }
  t <- info_env$known_types[[type_name]]
  if (is.null(t)) return(sprintf("Did not find the predefined type %s", type_name))
  node$internal_type <- t
  t
}
function_registry_global$add(
  name = "mersenne_twister", num_args = 1, arg_names = "seed",
  docu = paste0(
    "mersenne_twister(seed)\n",
    "Random number engine; the same numbers as set.seed(seed) with R's default RNGkind(). ",
    "Pass it to normal() or uniform()."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_random_constructor(node, vars_list, info_env, function_registry, "mersenne_twister", c(seed = "double"))
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::make_mersenne_twister", deriv_possible = TRUE
)
function_registry_global$add(
  name = "normal", num_args = 3, arg_names = c("engine", "mean", "sd"),
  defaults = list(mean = 0, sd = 1),
  docu = paste0(
    "normal(engine, mean = 0, sd = 1)\n",
    "Normal distribution owning a copy of engine. draw(dist, n) gives the same numbers as rnorm(n, mean, sd). ",
    "dist$mean and dist$sd are read-only."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_random_constructor(node, vars_list, info_env, function_registry, "normal",
                             c(engine = "mersenne_twister", mean = "double", sd = "double"))
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::make_normal", deriv_possible = TRUE
)
function_registry_global$add(
  name = "uniform", num_args = 3, arg_names = c("engine", "min", "max"),
  defaults = list(min = 0, max = 1),
  docu = paste0(
    "uniform(engine, min = 0, max = 1)\n",
    "Uniform distribution owning a copy of engine. draw(dist, n) gives the same numbers as runif(n, min, max). ",
    "dist$min and dist$max are read-only."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_random_constructor(node, vars_list, info_env, function_registry, "uniform",
                             c(engine = "mersenne_twister", min = "double", max = "double"))
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::make_uniform", deriv_possible = TRUE
)
function_registry_global$add(
  name = "draw", num_args = 2, arg_names = c(NA, NA),
  docu = paste0(
    "draw(dist, n)\n",
    "n random numbers of dist (created by normal() or uniform()); advances the engine of dist."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    dist <- infer(node$args[[1L]], vars_list, info_env, function_registry)
    if (is.character(dist)) return(dist)
    if (!(inherits(dist, "new_type_node") && dist$name %in% c("normal", "uniform"))) {
      return("draw: dist has to be created by normal() or uniform()")
    }
    if (dist$get_const_or_mut() == "const") {
      return("draw: dist cannot be const (drawing advances its engine)")
    }
    n <- infer(node$args[[2L]], vars_list, info_env, function_registry)
    if (is.character(n)) return(n)
    if (!is_scalar_of(n, c("double", "integer", "int"))) {
      return("draw: n has to be a scalar integer")
    }
    t <- make_inferred_type("vector", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    t
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::draw", deriv_possible = TRUE
)
# sample(e, x, ...) / sample_int(e, n, ...): a missing size / prob is the default literal NA
is_missing_default <- function(arg) {
  inherits(arg, "literal_node") && identical(as.character(arg$name), "NA")
}
is_sample_operand <- function(t, base_types) {
  inherits(t, "pre_type_node") && t$get_base_type() %in% base_types &&
    (t$get_data_struct() %in% c("scalar", "vector") || is_range_type(t))
}
infer_sample <- function(node, vars_list, info_env, function_registry, fname) {
  all_types <- lapply(node$args, function(arg) {
    infer(arg, vars_list, info_env, function_registry)
  })
  for (t in all_types) if (is.character(t)) return(t)
  numeric_types <- c("double", "integer", "int")
  engine <- all_types[[1L]]
  if (!is_options_type(engine, "mersenne_twister")) {
    return(sprintf("%s: engine has to be created by mersenne_twister()", fname))
  }
  if (engine$get_const_or_mut() == "const") {
    return(sprintf("%s: engine cannot be const (sampling advances it)", fname))
  }
  x <- all_types[[2L]]
  if (fname == "sample_int") {
    if (!is_scalar_of(x, numeric_types)) return("sample_int: n has to be a scalar integer")
  } else if (!is_sample_operand(x, c(numeric_types, "logical"))) {
    return("sample: x has to be a vector or scalar of type double, integer or logical")
  }
  if (!is_missing_default(node$args[[3L]]) && !is_scalar_of(all_types[[3L]], numeric_types)) {
    return(sprintf("%s: size has to be a scalar integer", fname))
  }
  if (!is_scalar_of(all_types[[4L]], c("logical", numeric_types))) {
    return(sprintf("%s: replace has to be a scalar logical", fname))
  }
  if (!is_missing_default(node$args[[5L]]) && !is_sample_operand(all_types[[5L]], numeric_types)) {
    return(sprintf("%s: prob has to be a double vector", fname))
  }
  base_type <- if (fname == "sample_int") "integer" else x$get_base_type()
  t <- make_inferred_type("vector", base_type, info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  t
}
function_registry_global$add(
  name = "sample", num_args = 5, arg_names = c("engine", "x", "size", "replace", "prob"),
  defaults = list(size = NA, replace = FALSE, prob = NA),
  docu = paste0(
    "sample(engine, x, size = length(x), replace = FALSE, prob = NULL)\n",
    "Like R's sample() after set.seed(seed) for engine = mersenne_twister(seed); advances engine. ",
    "As in R, a single number x >= 1 means sample(1:x). ",
    "Differs from R for x > 1e7 without replace and prob and size <= x / 2 (R then uses hashing)."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_sample(node, vars_list, info_env, function_registry, "sample")
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::sample", deriv_possible = TRUE
)
function_registry_global$add(
  name = "sample_int", num_args = 5, arg_names = c("engine", "n", "size", "replace", "prob"),
  defaults = list(size = NA, replace = FALSE, prob = NA),
  docu = paste0(
    "sample_int(engine, n, size = n, replace = FALSE, prob = NULL)\n",
    "Like R's sample.int() after set.seed(seed) for engine = mersenne_twister(seed); advances engine. ",
    "Differs from R for n > 1e7 without replace and prob and size <= n / 2 (R then uses hashing)."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_sample(node, vars_list, info_env, function_registry, "sample_int")
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::sample_int", deriv_possible = TRUE
)
# d*/p*/q*: recycled like R; scalar if all given numbers are scalars.
# A default NA marks a missing argument (see is_missing_default).
infer_density <- function(node, vars_list, info_env, function_registry, fname, kinds, flags = "log",
                          exclusive = NULL, one_required = FALSE, unsupported = NULL) {
  all_types <- lapply(node$args, function(arg) {
    infer(arg, vars_list, info_env, function_registry)
  })
  for (t in all_types) if (is.character(t)) return(t)
  missing <- vapply(node$args[seq_along(kinds)], is_missing_default, logical(1L))
  names(missing) <- kinds
  for (u in unsupported) {
    if (!missing[[u]]) return(sprintf("%s: %s is not supported yet", fname, u))
  }
  if (!is.null(exclusive)) {
    if (all(!missing[exclusive])) {
      return(sprintf("%s: specify %s or %s but not both", fname, exclusive[[1L]], exclusive[[2L]]))
    }
    if (one_required && all(missing[exclusive])) {
      return(sprintf("%s: %s or %s has to be given", fname, exclusive[[1L]], exclusive[[2L]]))
    }
  }
  for (i in seq_along(kinds)) {
    if (missing[[i]]) next
    if (!is_sample_operand(all_types[[i]], c("double", "integer", "int"))) {
      return(sprintf("%s: %s has to be a double vector or scalar", fname, kinds[[i]]))
    }
  }
  for (i in seq_along(flags)) {
    if (!is_scalar_of(all_types[[length(kinds) + i]], c("logical", "bool"))) {
      return(sprintf("%s: %s has to be a scalar logical", fname, flags[[i]]))
    }
  }
  given <- all_types[seq_along(kinds)][!missing]
  all_scalar <- all(vapply(given, function(t) t$get_data_struct() == "scalar", logical(1L)))
  t <- make_inferred_type(if (all_scalar) "scalar" else "vector", "double", info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  t
}
function_registry_global$add(
  name = "dnorm", num_args = 4, arg_names = c("x", "mean", "sd", "log"),
  defaults = list(mean = 0, sd = 1, log = FALSE),
  docu = paste0(
    "dnorm(x, mean = 0, sd = 1, log = FALSE)\n",
    "Density of the normal distribution, like R's dnorm. Derivatives w.r.t. x, mean and sd."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_density(node, vars_list, info_env, function_registry, "dnorm", c("x", "mean", "sd"))
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::normal_density", deriv_possible = TRUE
)
function_registry_global$add(
  name = "dunif", num_args = 4, arg_names = c("x", "min", "max", "log"),
  defaults = list(min = 0, max = 1, log = FALSE),
  docu = paste0(
    "dunif(x, min = 0, max = 1, log = FALSE)\n",
    "Density of the uniform distribution, like R's dunif. Derivatives w.r.t. min and max."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_density(node, vars_list, info_env, function_registry, "dunif", c("x", "min", "max"))
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::uniform_density", deriv_possible = TRUE
)
density_functions <- list(
  list(name = "dpois", kinds = c("x", "lambda"), cpp_name = "etr::poisson_density",
       docu = "Poisson. Derivatives w.r.t. lambda."),
  list(name = "dbinom", kinds = c("x", "size", "prob"), cpp_name = "etr::binomial_density",
       docu = "Binomial. Derivatives w.r.t. prob."),
  list(name = "dnbinom", kinds = c("x", "size", "prob", "mu"), defaults = list(prob = NA, mu = NA),
       exclusive = c("prob", "mu"), one_required = TRUE, cpp_name = "etr::negative_binomial_density",
       docu = "Negative binomial; give prob or mu. Derivatives w.r.t. size and prob / mu."),
  list(name = "dgeom", kinds = c("x", "prob"), cpp_name = "etr::geometric_density",
       docu = "Geometric. Derivatives w.r.t. prob."),
  list(name = "dhyper", kinds = c("x", "m", "n", "k"), cpp_name = "etr::hypergeometric_density",
       docu = "Hypergeometric. No derivatives (all arguments are counts)."),
  list(name = "dexp", kinds = c("x", "rate"), defaults = list(rate = 1), cpp_name = "etr::exponential_density",
       docu = "Exponential. Derivatives w.r.t. x and rate."),
  list(name = "dgamma", kinds = c("x", "shape", "rate", "scale"), defaults = list(rate = NA, scale = NA),
       exclusive = c("rate", "scale"), cpp_name = "etr::gamma_density",
       docu = "Gamma; rate = 1 if neither rate nor scale is given. Derivatives w.r.t. x, shape and rate / scale."),
  list(name = "dbeta", kinds = c("x", "shape1", "shape2", "ncp"), defaults = list(ncp = NA),
       cpp_name = "etr::beta_density",
       docu = "Beta; noncentral if ncp is given. Derivatives w.r.t. x, shape1 and shape2 (not with ncp)."),
  list(name = "dlnorm", kinds = c("x", "meanlog", "sdlog"), defaults = list(meanlog = 0, sdlog = 1),
       cpp_name = "etr::lognormal_density", docu = "Log-normal. Derivatives w.r.t. x, meanlog and sdlog."),
  list(name = "dlogis", kinds = c("x", "location", "scale"), defaults = list(location = 0, scale = 1),
       cpp_name = "etr::logistic_density", docu = "Logistic. Derivatives w.r.t. x, location and scale."),
  list(name = "dcauchy", kinds = c("x", "location", "scale"), defaults = list(location = 0, scale = 1),
       cpp_name = "etr::cauchy_density", docu = "Cauchy. Derivatives w.r.t. x, location and scale."),
  list(name = "dweibull", kinds = c("x", "shape", "scale"), defaults = list(scale = 1),
       cpp_name = "etr::weibull_density", docu = "Weibull. Derivatives w.r.t. x, shape and scale."),
  list(name = "dt", kinds = c("x", "df", "ncp"), defaults = list(ncp = NA), unsupported = "ncp",
       cpp_name = "etr::t_density", docu = "Student t (ncp not supported yet). Derivatives w.r.t. x and df."),
  list(name = "dchisq", kinds = c("x", "df", "ncp"), defaults = list(ncp = NA),
       cpp_name = "etr::chi_squared_density",
       docu = "Chi-squared; noncentral if ncp is given. Derivatives w.r.t. x and df (not with ncp)."),
  list(name = "df", kinds = c("x", "df1", "df2", "ncp"), defaults = list(ncp = NA),
       cpp_name = "etr::f_density",
       docu = "F; noncentral if ncp is given. Derivatives w.r.t. x, df1 and df2 (not with ncp)."),
  list(name = "dwilcox", kinds = c("x", "m", "n"), cpp_name = "etr::wilcoxon_density",
       docu = "Wilcoxon rank sum statistic. No derivatives (all arguments are counts)."),
  list(name = "dsignrank", kinds = c("x", "n"), cpp_name = "etr::signed_rank_density",
       docu = "Wilcoxon signed rank statistic. No derivatives (all arguments are counts).")
)
for (density_function in density_functions) {
  local({
    entry <- density_function
    signature <- vapply(entry$kinds, function(kind) {
      if (kind %in% names(entry$defaults)) paste0(kind, " = ", deparse(entry$defaults[[kind]])) else kind
    }, character(1L))
    function_registry_global$add(
      name = entry$name, num_args = length(entry$kinds) + 1L, arg_names = c(entry$kinds, "log"),
      defaults = c(entry$defaults, list(log = FALSE)),
      docu = paste0(
        entry$name, "(", paste(signature, collapse = ", "), ", log = FALSE)\n",
        "Density like R's ", entry$name, ". ", entry$docu
      ),
      infer_fct = function(node, vars_list, info_env, function_registry) {
        infer_density(node, vars_list, info_env, function_registry, entry$name, entry$kinds,
                      exclusive = entry$exclusive, one_required = isTRUE(entry$one_required),
                      unsupported = entry$unsupported)
      },
      check_fct = mock,
      group = "function_node", cpp_name = entry$cpp_name, deriv_possible = TRUE
    )
  })
}
rm(density_function, density_functions)
function_registry_global$add(
  name = "dmultinom", num_args = 4, arg_names = c("x", "size", "prob", "log"),
  defaults = list(size = NA, log = FALSE),
  docu = paste0(
    "dmultinom(x, size = NULL, prob, log = FALSE)\n",
    "Multinomial probability, like R's dmultinom; returns a scalar. Derivatives w.r.t. prob."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    for (t in all_types) if (is.character(t)) return(t)
    numeric_types <- c("double", "integer", "int")
    if (!is_sample_operand(all_types[[1L]], numeric_types)) {
      return("dmultinom: x has to be a double vector or scalar")
    }
    if (!is_missing_default(node$args[[2L]]) && !is_scalar_of(all_types[[2L]], numeric_types)) {
      return("dmultinom: size has to be a scalar")
    }
    if (!is_sample_operand(all_types[[3L]], numeric_types)) {
      return("dmultinom: prob has to be a double vector or scalar")
    }
    if (!is_scalar_of(all_types[[4L]], c("logical", "bool"))) {
      return("dmultinom: log has to be a scalar logical")
    }
    t <- make_inferred_type("scalar", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    t
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::multinomial_density", deriv_possible = TRUE
)
# r*: engine-first; parameters recycled like R; always a vector
infer_draw <- function(node, vars_list, info_env, function_registry, fname, kinds, base_type,
                       exclusive = NULL, one_required = FALSE, unsupported = NULL) {
  all_types <- lapply(node$args, function(arg) {
    infer(arg, vars_list, info_env, function_registry)
  })
  for (t in all_types) if (is.character(t)) return(t)
  numeric_types <- c("double", "integer", "int")
  engine <- all_types[[1L]]
  if (!is_options_type(engine, "mersenne_twister")) {
    return(sprintf("%s: engine has to be created by mersenne_twister()", fname))
  }
  if (engine$get_const_or_mut() == "const") {
    return(sprintf("%s: engine cannot be const (drawing advances it)", fname))
  }
  if (!is_sample_operand(all_types[[2L]], numeric_types)) {
    return(sprintf("%s: n has to be a number or a vector", fname))
  }
  parameters <- node$args[-(1:2)]
  missing <- vapply(parameters, is_missing_default, logical(1L))
  names(missing) <- kinds
  for (u in unsupported) {
    if (!missing[[u]]) return(sprintf("%s: %s is not supported yet", fname, u))
  }
  if (!is.null(exclusive)) {
    if (all(!missing[exclusive])) {
      return(sprintf("%s: specify %s or %s but not both", fname, exclusive[[1L]], exclusive[[2L]]))
    }
    if (one_required && all(missing[exclusive])) {
      return(sprintf("%s: %s or %s has to be given", fname, exclusive[[1L]], exclusive[[2L]]))
    }
  }
  for (i in seq_along(kinds)) {
    if (missing[[i]]) next
    if (!is_sample_operand(all_types[[2L + i]], numeric_types)) {
      return(sprintf("%s: %s has to be a double vector or scalar", fname, kinds[[i]]))
    }
  }
  # rnbinom(mu = ) is double in R (C_rnbinom_mu is DEFRAND2_REAL)
  if (fname == "rnbinom" && !missing[["mu"]]) base_type <- "double"
  t <- make_inferred_type("vector", base_type, info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  t
}
draw_functions <- list(
  list(name = "rnorm", kinds = c("mean", "sd"), defaults = list(mean = 0, sd = 1), cpp_name = "etr::normal_draws"),
  list(name = "runif", kinds = c("min", "max"), defaults = list(min = 0, max = 1), cpp_name = "etr::uniform_draws"),
  list(name = "rexp", kinds = "rate", defaults = list(rate = 1), cpp_name = "etr::exponential_draws"),
  list(name = "rgamma", kinds = c("shape", "rate", "scale"), defaults = list(rate = NA, scale = NA),
       exclusive = c("rate", "scale"), cpp_name = "etr::gamma_draws"),
  list(name = "rbeta", kinds = c("shape1", "shape2", "ncp"), defaults = list(ncp = NA), cpp_name = "etr::beta_draws"),
  list(name = "rchisq", kinds = c("df", "ncp"), defaults = list(ncp = NA), cpp_name = "etr::chi_squared_draws"),
  list(name = "rt", kinds = c("df", "ncp"), defaults = list(ncp = NA), cpp_name = "etr::t_draws"),
  list(name = "rf", kinds = c("df1", "df2", "ncp"), defaults = list(ncp = NA), cpp_name = "etr::f_draws"),
  list(name = "rlnorm", kinds = c("meanlog", "sdlog"), defaults = list(meanlog = 0, sdlog = 1),
       cpp_name = "etr::lognormal_draws"),
  list(name = "rlogis", kinds = c("location", "scale"), defaults = list(location = 0, scale = 1),
       cpp_name = "etr::logistic_draws"),
  list(name = "rcauchy", kinds = c("location", "scale"), defaults = list(location = 0, scale = 1),
       cpp_name = "etr::cauchy_draws"),
  list(name = "rweibull", kinds = c("shape", "scale"), defaults = list(scale = 1), cpp_name = "etr::weibull_draws"),
  list(name = "rpois", kinds = "lambda", base_type = "integer", cpp_name = "etr::poisson_draws"),
  list(name = "rbinom", kinds = c("size", "prob"), base_type = "integer", cpp_name = "etr::binomial_draws"),
  list(name = "rgeom", kinds = "prob", base_type = "integer", cpp_name = "etr::geometric_draws"),
  list(name = "rnbinom", kinds = c("size", "prob", "mu"), defaults = list(prob = NA, mu = NA),
       exclusive = c("prob", "mu"), one_required = TRUE, base_type = "integer",
       cpp_name = "etr::negative_binomial_draws"),
  list(name = "rhyper", count_name = "nn", kinds = c("m", "n", "k"), base_type = "integer",
       cpp_name = "etr::hypergeometric_draws"),
  list(name = "rwilcox", count_name = "nn", kinds = c("m", "n"), base_type = "integer",
       cpp_name = "etr::wilcoxon_draws"),
  list(name = "rsignrank", count_name = "nn", kinds = "n", base_type = "integer",
       cpp_name = "etr::signed_rank_draws")
)
for (draw_function in draw_functions) {
  local({
    entry <- draw_function
    base_type <- if (is.null(entry$base_type)) "double" else entry$base_type
    count_name <- if (is.null(entry$count_name)) "n" else entry$count_name
    signature <- vapply(entry$kinds, function(kind) {
      if (kind %in% names(entry$defaults)) paste0(kind, " = ", deparse(entry$defaults[[kind]])) else kind
    }, character(1L))
    function_registry_global$add(
      name = entry$name, num_args = length(entry$kinds) + 2L, arg_names = c("engine", count_name, entry$kinds),
      defaults = entry$defaults,
      docu = paste0(
        entry$name, "(engine, ", count_name, ", ", paste(signature, collapse = ", "), ")\n",
        "Like R's ", entry$name, " after set.seed(seed) for engine = mersenne_twister(seed); advances engine. ",
        "Returns a ", base_type, " vector",
        if (base_type == "integer") " (NA where R would switch to double above .Machine$integer.max)" else "",
        ". No derivatives."
      ),
      infer_fct = function(node, vars_list, info_env, function_registry) {
        infer_draw(node, vars_list, info_env, function_registry, entry$name, entry$kinds, base_type,
                   exclusive = entry$exclusive, one_required = isTRUE(entry$one_required),
                   unsupported = entry$unsupported)
      },
      check_fct = mock,
      group = "function_node", cpp_name = entry$cpp_name, deriv_possible = TRUE
    )
  })
}
rm(draw_function, draw_functions)
function_registry_global$add(
  name = "rmultinom", num_args = 4, arg_names = c("engine", "n", "size", "prob"),
  docu = paste0(
    "rmultinom(engine, n, size, prob)\n",
    "Like R's rmultinom after set.seed(seed) for engine = mersenne_twister(seed); advances engine. ",
    "Returns an integer matrix with length(prob) rows and n columns. No derivatives."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    for (t in all_types) if (is.character(t)) return(t)
    numeric_types <- c("double", "integer", "int")
    engine <- all_types[[1L]]
    if (!is_options_type(engine, "mersenne_twister")) {
      return("rmultinom: engine has to be created by mersenne_twister()")
    }
    if (engine$get_const_or_mut() == "const") {
      return("rmultinom: engine cannot be const (drawing advances it)")
    }
    if (!is_scalar_of(all_types[[2L]], numeric_types)) return("rmultinom: n has to be a scalar")
    if (!is_scalar_of(all_types[[3L]], numeric_types)) return("rmultinom: size has to be a scalar")
    if (!is_sample_operand(all_types[[4L]], numeric_types)) {
      return("rmultinom: prob has to be a double vector or scalar")
    }
    t <- make_inferred_type("matrix", "integer", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    t
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::multinomial_draws", deriv_possible = TRUE
)
probability_functions <- list(
  list(name = "pnorm", kinds = c("q", "mean", "sd"), defaults = list(mean = 0, sd = 1),
       cpp_name = "etr::normal_cdf",
       docu = "Distribution function of the normal distribution, like R's pnorm. Derivatives w.r.t. q, mean and sd."),
  list(name = "plogis", kinds = c("q", "location", "scale"), defaults = list(location = 0, scale = 1),
       cpp_name = "etr::logistic_cdf",
       docu = "Distribution function of the logistic distribution, like R's plogis. Derivatives w.r.t. q, location and scale."),
  list(name = "qlogis", kinds = c("p", "location", "scale"), defaults = list(location = 0, scale = 1),
       cpp_name = "etr::logistic_quantile",
       docu = "Quantile function of the logistic distribution, like R's qlogis. Derivatives w.r.t. p, location and scale.")
)
for (probability_function in probability_functions) {
  local({
    entry <- probability_function
    defaults_string <- paste0(names(entry$defaults), " = ", unlist(entry$defaults), collapse = ", ")
    function_registry_global$add(
      name = entry$name, num_args = 5, arg_names = c(entry$kinds, "lower.tail", "log.p"),
      defaults = c(entry$defaults, list(lower.tail = TRUE, log.p = FALSE)),
      docu = paste0(
        entry$name, "(", entry$kinds[[1L]], ", ", defaults_string, ", lower.tail = TRUE, log.p = FALSE)\n",
        entry$docu
      ),
      infer_fct = function(node, vars_list, info_env, function_registry) {
        infer_density(node, vars_list, info_env, function_registry, entry$name, entry$kinds,
                      flags = c("lower.tail", "log.p"))
      },
      check_fct = mock,
      group = "function_node", cpp_name = entry$cpp_name, deriv_possible = TRUE
    )
  })
}
rm(probability_function, probability_functions)
function_registry_global$add(
  name = "logsumexp", num_args = 1, arg_names = NA,
  docu = paste0(
    "logsumexp(x)  # log(sum(exp(x))) without overflow; not in base R\n",
    "Derivative w.r.t. x: the softmax weights exp(x - logsumexp(x))."
  ),
  infer_fct = infer_reduce_fixed_type("double"),
  check_fct = mock, group = "unary_node", cpp_name = "etr::logsumexp"
)
function_registry_global$add(
  name = "cvode", num_args = c(5, 6), arg_names = c("rhs", "y0", "times", "params", "options", "jac"),
  defaults = list(options = quote(cvode_options())),
  docu = paste0(
    "cvode(rhs, y0, times, params, options = cvode_options(), jac)\n",
    "rhs: fn(t, y, ydot, params) writing ydot in place -- t a scalar double; ",
    "y, ydot double vectors (borrowed, ref); no return value.\n",
    "params is passed through unchanged and may be any type (double vector, ",
    "scalar, new_type struct); the rhs's 4th argument must match it.\n",
    "y0, times: double vectors (times[1] is t0). options: see cvode_options().\n",
    "jac (optional): fn(t, y, J, params) writing J = d ydot / d y in place -- ",
    "J a borrow_mat(double), zeroed before each call; no return value. ",
    "Without jac the Jacobian comes from difference quotients.\n",
    "Returns a length(times) x length(y0) matrix; row k is the state at times[k]."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    if (!(length(all_types) %in% c(5L, 6L))) {
      return("cvode expects 4 to 6 arguments")
    }
    if (length(all_types) == 6L && !inherits(all_types[[6L]], "fn_node")) {
      return("cvode: jac (argument 6) has to be a function")
    }
    if (!inherits(all_types[[1L]], "fn_node")) {
      return("The first argument to cvode has to be a function")
    }
    is_vec_double <- function(t) {
      inherits(t, "pre_type_node") && t$get_data_struct() == "vector" &&
        t$get_base_type() == "double"
    }
    if (!is_vec_double(all_types[[2L]])) {
      return("cvode: y0 (argument 2) has to be a double vector")
    }
    if (!is_vec_double(all_types[[3L]])) {
      return("cvode: times (argument 3) has to be a double vector")
    }
    # params (argument 4): opaque passthrough, any non-function value
    if (inherits(all_types[[4L]], "fn_node")) {
      return("cvode: params (argument 4) cannot be a function")
    }
    err <- check_solver_params_variable(node, all_types[[4L]], "cvode", 4L)
    if (!is.null(err)) return(err)
    if (info_env$real_type == "etr::ReverseDouble" && !is_vec_double(all_types[[4L]])) {
      return("cvode: in reverse mode params (argument 4) has to be a double vector")
    }
    if (!is_options_type(all_types[[5L]], "cvode_options")) {
      return("cvode: options (argument 5) has to be created by cvode_options()")
    }
    make_inferred_type("matrix", "double", info_env$r_fct, info_env$real_type)
  },
  check_fct = function(node, vars_types_list, info_env) {
    # inline fn: the arg is the fn_node; named fn: infer() cached it as internal_type
    f <- node$args[[1L]]
    if (!inherits(f, "fn_node")) f <- f$internal_type
    if (!inherits(f, "fn_node")) return() # TODO: we have to write here into node$error
    args_to_f <- f$args_f
    if (length(args_to_f) != 4L) {
      node$error <- "the function passed to cvode has to accept exactly 4 arguments (t, y, ydot, params)"
      return()
    }
    t_arg <- args_to_f[[1L]]
    if (inherits(t_arg, "pre_type_node") &&
        !(t_arg$get_base_type() == "double" && t_arg$get_data_struct() == "scalar")) {
      node$error <- "cvode: the first rhs argument (t) has to be a scalar double"
      return()
    }
    for (i in 2:3) {
      ai <- args_to_f[[i]]
      if (inherits(ai, "pre_type_node")) {
        # y and ydot view SUNDIALS memory: must be borrow_vec, not an owned vec
        if (!(ai$get_data_struct_verbose() %in% c("borrow_vec", "borrow_vector"))) {
          node$error <- "cvode: rhs arguments y and ydot have to be borrow_vec(double) (they view the solver's memory)"
          return()
        }
        if (ai$get_base_type() != "double") {
          node$error <- "cvode: rhs arguments y and ydot have to contain doubles"
          return()
        }
      }
    }
    # rhs's 4th arg must match whatever was passed as cvode()'s params
    compare_types_passed_to_fn(node, args_to_f[[4L]], node$args[[4L]]$internal_type)
    ret_from_f <- f$return_type
    if (inherits(ret_from_f, "pre_type_node") && ret_from_f$get_base_type() != "void") {
      node$error <- "the function passed to cvode must not return a value (it writes ydot in place)"
      return()
    }
    if (length(node$args) == 6L) {
      check_solver_jac(node, "cvode", 6L, 4L,
                       c(t = "scalar", y = "vec", J = "mat", params = "params"))
    }
  },
 group = "function_node", cpp_name = "a2a::cvode_solve", deriv_possible = TRUE,
 valid_fn_context = TRUE
)
function_registry_global$add(
  name = "ida", num_args = c(7, 8),
  arg_names = c("res", "y0", "yp0", "times", "params", "id", "options", "jac"),
  defaults = list(options = quote(ida_options())),
  docu = paste0(
    "ida(res, y0, yp0, times, params, id, options = ida_options(), jac)\n",
    "res: fn(t, y, yp, r, params) writing the residual r = F(t, y, yp) in place -- ",
    "t a scalar double; y, yp, r double vectors (borrowed, ref); no return value.\n",
    "params is passed through unchanged and may be any type; the res's 5th argument must match it.\n",
    "y0, yp0, times, id: double vectors (times[1] is t0). id: 1 = differential, 0 = algebraic. ",
    "yp0 and the algebraic part of y0 are corrected by IDACalcIC.\n",
    "options: see ida_options().\n",
    "jac (optional): fn(t, cj, y, yp, J, params) writing J = dF/dy + cj * dF/dyp in place -- ",
    "t, cj scalar doubles; J a borrow_mat(double), zeroed before each call; no return value. ",
    "Without jac the Jacobian comes from difference quotients.\n",
    "Derivatives (forward / reverse, jacobian(), gradient()) w.r.t. y0 and params via IDAS ",
    "forward sensitivities or the adjoint (options$sensitivity); hessian() via the second-order ",
    "adjoint. In reverse mode params has to be a double vector. The adjoint and hessian() need ",
    "a DAE of index 1 in which algebraic variables (id = 0) appear without yp. ",
    "yp0 and the algebraic part of y0 are only initial guesses and get no derivative.\n",
    "Returns a length(times) x length(y0) matrix; row k is the state at times[k]."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    if (!(length(all_types) %in% c(7L, 8L))) {
      return("ida expects 6 to 8 arguments")
    }
    if (length(all_types) == 8L && !inherits(all_types[[8L]], "fn_node")) {
      return("ida: jac (argument 8) has to be a function")
    }
    if (!inherits(all_types[[1L]], "fn_node")) {
      return("The first argument to ida has to be a function")
    }
    is_vec_double <- function(t) {
      inherits(t, "pre_type_node") && t$get_data_struct() == "vector" &&
        t$get_base_type() == "double"
    }
    vector_args <- c(y0 = 2L, yp0 = 3L, times = 4L, id = 6L)
    for (name in names(vector_args)) {
      i <- vector_args[[name]]
      if (!is_vec_double(all_types[[i]])) {
        return(sprintf("ida: %s (argument %d) has to be a double vector", name, i))
      }
    }
    if (inherits(all_types[[5L]], "fn_node")) {
      return("ida: params (argument 5) cannot be a function")
    }
    err <- check_solver_params_variable(node, all_types[[5L]], "ida", 5L)
    if (!is.null(err)) return(err)
    if (info_env$real_type == "etr::ReverseDouble" && !is_vec_double(all_types[[5L]])) {
      return("ida: in reverse mode params (argument 5) has to be a double vector")
    }
    if (!is_options_type(all_types[[7L]], "ida_options")) {
      return("ida: options (argument 7) has to be created by ida_options()")
    }
    make_inferred_type("matrix", "double", info_env$r_fct, info_env$real_type)
  },
  check_fct = function(node, vars_types_list, info_env) {
    f <- node$args[[1L]]
    if (!inherits(f, "fn_node")) f <- f$internal_type
    if (!inherits(f, "fn_node")) return()
    args_to_f <- f$args_f
    if (length(args_to_f) != 5L) {
      node$error <- "the function passed to ida has to accept exactly 5 arguments (t, y, yp, r, params)"
      return()
    }
    t_arg <- args_to_f[[1L]]
    if (inherits(t_arg, "pre_type_node") &&
        !(t_arg$get_base_type() == "double" && t_arg$get_data_struct() == "scalar")) {
      node$error <- "ida: the first res argument (t) has to be a scalar double"
      return()
    }
    for (i in 2:4) {
      ai <- args_to_f[[i]]
      if (inherits(ai, "pre_type_node")) {
        if (!(ai$get_data_struct_verbose() %in% c("borrow_vec", "borrow_vector"))) {
          node$error <- "ida: res arguments y, yp and r have to be borrow_vec(double) (they view the solver's memory)"
          return()
        }
        if (ai$get_base_type() != "double") {
          node$error <- "ida: res arguments y, yp and r have to contain doubles"
          return()
        }
      }
    }
    compare_types_passed_to_fn(node, args_to_f[[5L]], node$args[[5L]]$internal_type)
    ret_from_f <- f$return_type
    if (inherits(ret_from_f, "pre_type_node") && ret_from_f$get_base_type() != "void") {
      node$error <- "the function passed to ida must not return a value (it writes r in place)"
      return()
    }
    if (length(node$args) == 8L) {
      check_solver_jac(node, "ida", 8L, 5L,
                       c(t = "scalar", cj = "scalar", y = "vec", yp = "vec", J = "mat", params = "params"))
    }
  },
 group = "function_node", cpp_name = "a2a::ida_solve", deriv_possible = TRUE,
 valid_fn_context = TRUE
)
function_registry_global$add(
  name = "nnls", num_args = 2, arg_names = c(NA, NA),
  docu = "nnls(a, b)  # both required; a: matrix, b: vector -> non-negative least-squares solution vector",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    if (length(all_types) != 2L) {
      return("nnls expects 2 arguments")
    }
    for (tp in all_types) {
      err <- check_operand_type(tp, node)
      if (!is.null(err)) return(err)
    }
    t <- make_inferred_type("vector", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
 group = "function_node", cpp_name = "etr::nnls", deriv_possible = FALSE
)

# jacobian, jacobian_sparse, jacobian_banded; the structured ones need a
# sparsity pattern, so colouring is required and a missing pattern is an error
infer_jacobian <- function(node, vars_list, info_env, function_registry, fname) {
  structured <- fname != "jacobian"
  opts <- jacobian_colouring_args(node, info_env$real_type, vars_list)
  if (is.character(opts)) return(opts)
  coloured <- vapply(node$args, inherits, logical(1), "cpp_code_node")
  if (structured && opts$colouring == "none" && !any(coloured)) {
    return(sprintf("%s needs colouring = \"static\", n = <integer literal> or colouring = \"runtime\"", fname))
  }
  pos_args <- node$args[!coloured]
  all_types <- lapply(pos_args, function(arg) {
    infer(arg, vars_list, info_env, function_registry)
  })
  if (!(length(all_types) %in% c(2L, 3L))) {
    return(sprintf("%s expects 2 or 3 arguments", fname))
  }
  if (!inherits(all_types[[1L]], "fn_node")) {
    return(sprintf("The first argument to %s has to be a function", fname))
  }
  x_type <- all_types[[2L]]
  if (!inherits(x_type, "pre_type_node")) {
    return(sprintf("Found unexpected type of argument 2 to %s", fname))
  }
  if (x_type$get_data_struct() != "vector") {
    return(sprintf("The second argument to %s has to be a vector", fname))
  }
  if (x_type$get_base_type() != "double") {
    return(sprintf("The second argument to %s has to be a vector containing doubles", fname))
  }
  has_extra <- length(pos_args) == 3L
  if (has_extra) {
    extra_type <- all_types[[3L]]
    if (inherits(extra_type, "fn_node")) {
      return(sprintf("The third argument to %s (data passed to the function) cannot itself be a function", fname))
    }
    if (inherits(extra_type, "pre_type_node") && extra_type$get_base_type() == "character") {
      return(sprintf("The third argument to %s (data passed to the function) cannot be a character/string", fname))
    }
  }
  # plain double translation: f alone runs with Dual (forward mode)
  if (info_env$real_type == "etr::Double") {
    fn <- runtime_colouring_fn(pos_args[[1L]], vars_list)
    if (is.null(fn)) {
      return(sprintf("%s: without translate(derivative = ...) f has to be a named fn, not an inline fn", fname))
    }
    no_ad <- function_registry$function_names[!function_registry$deriv_possibles]
    err <- runtime_colouring_reverse_error(
      fn, vars_list, sprintf("%s without translate(derivative = ...)", fname), c(ad_only_fcts, no_ad)
    )
    if (!is.null(err)) return(err)
    pos_args[[1L]]$functor_scalar <- "etr::Dual"
  }
  f <- all_types[[1L]]
  expected_n <- if (has_extra) 2L else 1L
  if (length(f$args_f) != expected_n) {
    return(sprintf(
      "the function passed to %s has to accept exactly %d argument%s%s",
      fname, expected_n, if (expected_n == 1L) "" else "s",
      if (has_extra) " (the vector, then the extra data argument)" else ""
    ))
  }
  a1 <- f$args_f[[1L]]
  if (!inherits(a1, "pre_type_node") || a1$get_base_type() != "double" ||
      a1$get_data_struct() != "vector") {
    return(sprintf("the function passed to %s has to accept a double vector as its first argument", fname))
  }
  ret <- f$return_type
  if (!inherits(ret, "pre_type_node") || ret$get_base_type() != "double" ||
      ret$get_data_struct() != "vector") {
    return(sprintf("the function passed to %s has to return a double vector", fname))
  }
  if (opts$colouring == "static" && !any(coloured)) {
    col <- colouring_of_fn(f, opts$n, function_registry)
    if (is.character(col) && structured) {
      return(sprintf("%s: no static sparsity pattern for f (%s); use colouring = \"runtime\"", fname, col))
    }
    if (is.character(col)) {
      warning(sprintf("jacobian: colouring not used (%s); one sweep per column instead", col),
        call. = FALSE)
    } else {
      node$args[[length(node$args) + 1L]] <- cpp_code_node$new(
        colouring_cpp(col, opts$n), sprintf("colouring = \"static\", n = %dL", opts$n)
      )
      split <- dense_row_split(col$rows, opts$n)
      if (fname != "jacobian_banded" && split$k > 0L) {
        warning(sprintf(
          "%s: %d dense row%s; colouring = \"runtime\" needs %d sweeps instead of %d",
          fname, split$k, if (split$k == 1L) "" else "s", split$sweeps, max(c(0L, col$color))
        ), call. = FALSE)
      }
    }
  }
  if (opts$colouring == "runtime" && !any(coloured)) {
    node$args[[length(node$args) + 1L]] <- cpp_code_node$new(
      runtime_colouring_cpp(runtime_colouring_fn(pos_args[[1L]], vars_list)),
      "colouring = \"runtime\""
    )
  }
  if (structured) {
    t <- info_env$known_types[[paste0(fname, "_result")]]
    if (is.null(t)) {
      return(sprintf("Did not find %s_result type which is required as return type for %s", fname, fname))
    }
  } else {
    t <- make_inferred_type("matrix", "double", info_env$r_fct, info_env$real_type)
  }
  node$internal_type <- t
  return(t)
}

check_jacobian <- function(node, vars_types_list, info_env) {
  # inline fn: the arg is the fn_node itself; named fn: infer() cached it as internal_type
  f <- node$args[[1L]]
  if (!inherits(f, "fn_node")) f <- f$internal_type
  if (!inherits(f, "fn_node")) return()
  args_to_f <- f$args_f
  arg1 <- node$args[[2L]]
  # x is copied into the Dual / tape vector anyway
  compare_types_passed_to_fn(node, args_to_f[[1L]], arg1$internal_type, allow_borrow_to_owned = TRUE)
  if (length(args_to_f) == 2L) {
    arg2 <- node$args[[3L]]
    compare_types_passed_to_fn(node, args_to_f[[2L]], arg2$internal_type)
  }
}

function_registry_global$add(
  name = "jacobian", num_args = c(2, 3, 4, 5), arg_names = c(NA, NA, NA),
  docu = paste0(
    "jacobian(f, x[, data][, colouring = \"static\", n = <integer literal> | colouring = \"runtime\"])\n",
    "f: fn() taking a double vector (and optionally a second argument) and ",
    "returning a double vector; x: double vector.\n",
    "data is optional (any non-function, non-character value) and is passed to f ",
    "unchanged -- when given, f takes a second argument of that type.\n",
    "Returns the m-by-n Jacobian (m = length of f's result, n = length(x)).\n",
    "colouring = \"static\" (forward mode): sparsity pattern of f worked out at translation ",
    "for length(x) == n, one sweep per colour instead of per column.\n",
    "colouring = \"runtime\" (forward mode): pattern recorded at every call from one ",
    "reverse-mode run of f; f has to be a named fn.\n",
    "Without translate(derivative = ...) only f runs in forward mode (f has to be a named fn ",
    "without borrow arguments); the rest of the translation stays plain double."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_jacobian(node, vars_list, info_env, function_registry, "jacobian")
  },
  check_fct = check_jacobian,
  group = "function_node", cpp_name = "etr::jacobian", valid_fn_context = TRUE
)
function_registry_global$add(
  name = "jacobian_sparse", num_args = c(2, 3, 4, 5), arg_names = c(NA, NA, NA),
  docu = paste0(
    "jacobian_sparse(f, x[, data], colouring = \"static\", n = <integer literal> | colouring = \"runtime\")\n",
    "Like jacobian, but only the entries of f's sparsity pattern are computed and stored ",
    "(CSC, 0-based, as SUNDIALS' SUNMatrix_Sparse).\n",
    "Returns a jacobian_sparse_result with $m, $n, $indexptrs, $indexvals, $data; ",
    "returned to R as a Matrix::dgCMatrix."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_jacobian(node, vars_list, info_env, function_registry, "jacobian_sparse")
  },
  check_fct = check_jacobian,
  group = "function_node", cpp_name = "etr::jacobian_sparse", valid_fn_context = TRUE
)
function_registry_global$add(
  name = "jacobian_banded", num_args = c(2, 3, 4, 5), arg_names = c(NA, NA, NA),
  docu = paste0(
    "jacobian_banded(f, x[, data], colouring = \"static\", n = <integer literal> | colouring = \"runtime\")\n",
    "Like jacobian for a square jacobian, but stored as band matrix (as SUNDIALS' ",
    "SUNMatrix_Band without LU scratch): mu/ml from f's sparsity pattern, ",
    "A(i, j) at data[j * ldim + mu + i - j] (0-based), ldim = mu + ml + 1.\n",
    "Returns a jacobian_banded_result with $n, $mu, $ml, $ldim, $data; ",
    "returned to R as a Matrix::dgCMatrix."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_jacobian(node, vars_list, info_env, function_registry, "jacobian_banded")
  },
  check_fct = check_jacobian,
  group = "function_node", cpp_name = "etr::jacobian_banded", valid_fn_context = TRUE
)

# gradient / hessian(f, x[, data]) / hvp(f, x, v[, data]): f is always recorded with
# ReverseDouble on its own part of the tape (reverse / forward-over-reverse)
infer_hessian <- function(node, vars_list, info_env, function_registry, fname) {
  n_vectors <- if (fname == "hvp") 2L else 1L
  all_types <- lapply(node$args, function(arg) {
    infer(arg, vars_list, info_env, function_registry)
  })
  if (!(length(all_types) %in% (1L + n_vectors + 0:1))) {
    return(sprintf("%s expects %d or %d arguments", fname, 1L + n_vectors, 2L + n_vectors))
  }
  if (!inherits(all_types[[1L]], "fn_node")) {
    return(sprintf("The first argument to %s has to be a function", fname))
  }
  for (i in 1L + seq_len(n_vectors)) {
    t <- all_types[[i]]
    if (!inherits(t, "pre_type_node") || t$get_data_struct() != "vector" || t$get_base_type() != "double") {
      return(sprintf("Argument %d to %s has to be a double vector", i, fname))
    }
  }
  has_extra <- length(all_types) == 2L + n_vectors
  if (has_extra) {
    extra_type <- all_types[[2L + n_vectors]]
    if (inherits(extra_type, "fn_node")) {
      return(sprintf("The data passed to %s cannot itself be a function", fname))
    }
    if (inherits(extra_type, "pre_type_node") && extra_type$get_base_type() == "character") {
      return(sprintf("The data passed to %s cannot be a character/string", fname))
    }
  }
  err <- check_scalar_ad_fn(node, all_types[[1L]], has_extra, vars_list, info_env, function_registry, fname)
  if (!is.null(err)) return(err)
  if (fname == "value_and_gradient") {
    t <- info_env$known_types[["value_and_gradient_result"]]
    if (is.null(t)) return("Did not find the predefined type value_and_gradient_result")
    node$internal_type <- t
    return(t)
  }
  t <- make_inferred_type(if (fname == "hessian") "matrix" else "vector", "double", info_env$r_fct, info_env$real_type)
  node$internal_type <- t
  t
}
# f (node$args[[1]]) is differentiated on the tape: double vector (+ data) -> scalar double.
# Outside reverse translations it is rebound to ReverseDouble
check_scalar_ad_fn <- function(node, f, has_extra, vars_list, info_env, function_registry, fname) {
  if (info_env$real_type == "etr::ReverseDouble") {
    fn <- runtime_colouring_fn(node$args[[1L]], vars_list)
    if (!is.null(fn)) {
      err <- runtime_colouring_reverse_error(fn, vars_list, fname, c(ad_only_fcts, not_differentiable_fcts))
      if (!is.null(err)) return(err)
    }
  } else {
    fn <- runtime_colouring_fn(node$args[[1L]], vars_list)
    if (is.null(fn)) {
      return(sprintf("%s: f has to be a named fn, not an inline fn (unless translate(derivative = \"reverse\"))", fname))
    }
    no_ad <- function_registry$function_names[!function_registry$deriv_possibles]
    err <- runtime_colouring_reverse_error(fn, vars_list, fname, c(ad_only_fcts, no_ad, not_differentiable_fcts))
    if (!is.null(err)) return(err)
    node$args[[1L]]$functor_scalar <- "etr::ReverseDouble"
  }
  expected_n <- if (has_extra) 2L else 1L
  if (length(f$args_f) != expected_n) {
    return(sprintf(
      "the function passed to %s has to accept exactly %d argument%s%s",
      fname, expected_n, if (expected_n == 1L) "" else "s",
      if (has_extra) " (the vector, then the extra data argument)" else ""
    ))
  }
  a1 <- f$args_f[[1L]]
  if (!inherits(a1, "pre_type_node") || a1$get_base_type() != "double" ||
      a1$get_data_struct() != "vector") {
    return(sprintf("the function passed to %s has to accept a double vector as its first argument", fname))
  }
  ret <- f$return_type
  if (!inherits(ret, "pre_type_node") || ret$get_base_type() != "double" ||
      ret$get_data_struct() != "scalar") {
    return(sprintf("the function passed to %s has to return a scalar double", fname))
  }
  NULL
}
check_hessian <- function(node, extra_pos) {
  f <- node$args[[1L]]
  if (!inherits(f, "fn_node")) f <- f$internal_type
  if (!inherits(f, "fn_node")) return()
  args_to_f <- f$args_f
  # x is copied onto the tape anyway
  compare_types_passed_to_fn(node, args_to_f[[1L]], node$args[[2L]]$internal_type, allow_borrow_to_owned = TRUE)
  if (length(args_to_f) == 2L && length(node$args) >= extra_pos) {
    compare_types_passed_to_fn(node, args_to_f[[2L]], node$args[[extra_pos]]$internal_type)
  }
}
function_registry_global$add(
  name = "gradient", num_args = c(2, 3), arg_names = c("f", "x", "data"),
  docu = paste0(
    "gradient(f, x[, data])\n",
    "Gradient of a scalar f at x (reverse mode, one sweep, exact). f: named fn taking a ",
    "double vector (and optionally data) and returning a scalar double. Through cvode() ",
    "the adjoint (CVODES) is used: cost independent of length(x)."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_hessian(node, vars_list, info_env, function_registry, "gradient")
  },
  check_fct = function(node, vars_types_list, info_env) check_hessian(node, 3L),
  group = "function_node", cpp_name = "etr::gradient", valid_fn_context = TRUE
)
function_registry_global$add(
  name = "value_and_gradient", num_args = c(2, 3), arg_names = c("f", "x", "data"),
  docu = paste0(
    "value_and_gradient(f, x[, data])\n",
    "Like gradient, but also returns f(x) from the same evaluation: a value_and_gradient_result ",
    "with $value (double) and $gradient (double vector); returned to R as a list."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_hessian(node, vars_list, info_env, function_registry, "value_and_gradient")
  },
  check_fct = function(node, vars_types_list, info_env) check_hessian(node, 3L),
  group = "function_node", cpp_name = "etr::value_and_gradient", valid_fn_context = TRUE
)
function_registry_global$add(
  name = "hessian", num_args = c(2, 3), arg_names = c("f", "x", "data"),
  docu = paste0(
    "hessian(f, x[, data])\n",
    "n x n Hessian of a scalar f at x (forward-over-reverse, exact). f: named fn taking a ",
    "double vector (and optionally data) and returning a scalar double. Works in every ",
    "translation; an inline fn only with translate(derivative = \"reverse\")."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_hessian(node, vars_list, info_env, function_registry, "hessian")
  },
  check_fct = function(node, vars_types_list, info_env) check_hessian(node, 3L),
  group = "function_node", cpp_name = "etr::hessian", valid_fn_context = TRUE
)
function_registry_global$add(
  name = "hvp", num_args = c(3, 4), arg_names = c("f", "x", "v", "data"),
  docu = paste0(
    "hvp(f, x, v[, data])\n",
    "Hessian-vector product H %*% v of a scalar f at x, one sweep. Arguments as hessian; ",
    "v: double vector of length(x)."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_hessian(node, vars_list, info_env, function_registry, "hvp")
  },
  check_fct = function(node, vars_types_list, info_env) check_hessian(node, 4L),
  group = "function_node", cpp_name = "etr::hvp", valid_fn_context = TRUE
)
function_registry_global$add(
  name = "lbfgsb", num_args = c(8, 9), arg_names = c(NA, NA, NA, NA, NA, NA, NA, NA, NA),
  docu = paste0(
    "lbfgsb(f, x, lower, upper, maxit, factr, pgtol, lmm)\n",
    "lbfgsb(f, x, lower, upper, maxit, factr, pgtol, lmm, data)\n",
    "Bound-constrained L-BFGS-B (own C++ implementation, same arguments and ",
    "convergence codes as optim(method = \"L-BFGS-B\"); usable in pmap). f: fn() taking a double ",
    "vector and returning a scalar double. Under translate(derivative = \"forward\" ",
    "or \"reverse\") the gradient is exact (via jacobian); otherwise it is a ",
    "central-difference approximation.\n",
    "lower/upper: scalar (broadcast) or length(x) double; a non-finite entry ",
    "means that side is unbounded. maxit/lmm: scalar integer; factr/pgtol: ",
    "scalar double.\n",
    "data is optional (any non-function, non-character value) and is passed to f ",
    "unchanged -- when given, f takes a second argument of that type.\n",
    "Returns a struct with $par, $value, $convergence, $counts."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    if (info_env$real_type == "etr::Double") {
      warning("lbfgsb: gradient computed by finite differences; set translate(derivative = 'forward' or 'reverse') for exact derivatives")
    }
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    if (!(length(all_types) %in% c(8L, 9L))) {
      return("lbfgsb expects 8 or 9 arguments")
    }
    if (!inherits(all_types[[1L]], "fn_node")) {
      return("The first argument to lbfgsb has to be a function")
    }
    x_type <- all_types[[2L]]
    if (!inherits(x_type, "pre_type_node")) {
      return("Found unexpected type of argument 2 to lbfgsb")
    }
    if (x_type$get_data_struct() != "vector" || x_type$get_base_type() != "double") {
      return("The second argument to lbfgsb has to be a vector containing doubles")
    }
    for (i in c(3L, 4L)) {
      bt <- all_types[[i]]
      ok <- inherits(bt, "pre_type_node") &&
        bt$get_base_type() == "double" &&
        bt$get_data_struct() %in% c("scalar", "vector")
      if (!ok) {
        return(sprintf(
          "Argument %d (%s) to lbfgsb has to be a scalar or vector double",
          i, if (i == 3L) "lower" else "upper"
        ))
      }
    }
    scalar_num <- function(t, bases) {
      inherits(t, "pre_type_node") && t$get_data_struct() == "scalar" &&
        t$get_base_type() %in% bases
    }
    if (!scalar_num(all_types[[5L]], c("double", "integer", "int"))) {
      return("The fifth argument (maxit) to lbfgsb has to be a scalar integer")
    }
    if (!scalar_num(all_types[[6L]], "double")) {
      return("The sixth argument (factr) to lbfgsb has to be a scalar double")
    }
    if (!scalar_num(all_types[[7L]], "double")) {
      return("The seventh argument (pgtol) to lbfgsb has to be a scalar double")
    }
    if (!scalar_num(all_types[[8L]], c("double", "integer", "int"))) {
      return("The eighth argument (lmm) to lbfgsb has to be a scalar integer")
    }
    if (length(node$args) == 9L) {
      extra_type <- all_types[[9L]]
      if (inherits(extra_type, "fn_node")) {
        return("The ninth argument to lbfgsb (extra data passed to the function) cannot itself be a function")
      }
      if (inherits(extra_type, "pre_type_node") && extra_type$get_base_type() == "character") {
        return("The ninth argument to lbfgsb (extra data passed to the function) cannot be a character/string")
      }
    }
    if (is.null(info_env$known_types[["lbfgsb_result"]])) {
      return("Did not found lbfgsb_result type which is required as return type for lbfgsb")
    }
    return(info_env$known_types[["lbfgsb_result"]])
  },
  check_fct = function(node, vars_types_list, info_env) {
    # inline fn: the arg is the fn_node itself; named fn: infer() cached it as internal_type
    f <- node$args[[1L]]
    if (!inherits(f, "fn_node")) f <- f$internal_type
    if (!inherits(f, "fn_node")) return()
    args_to_f <- f$args_f
    ret_from_f <- f$return_type
    has_extra <- length(node$args) == 9L
    expected_n_args <- if (has_extra) 2L else 1L
    if (length(args_to_f) != expected_n_args) {
      node$error <- sprintf(
        "the function passed to lbfgsb has to accept exactly %d argument%s%s",
        expected_n_args, if (expected_n_args == 1L) "" else "s",
        if (has_extra) " (the parameter vector, then the extra data argument)" else ""
      )
    } else if (inherits(args_to_f[[1L]], "pre_type_node")) {
      atf <- args_to_f[[1L]]
      if (atf$get_base_type() != "double" || atf$get_data_struct() != "vector") {
        node$error <- "the function passed to lbfgsb has to accept a double vector as its argument"
      }
    }
    if (!inherits(ret_from_f, "pre_type_node")) {
      node$error <- "the function passed to lbfgsb has to return a scalar double"
    } else if (ret_from_f$get_base_type() != "double" ||
               ret_from_f$get_data_struct() != "scalar") {
      node$error <- "the function passed to lbfgsb has to return a scalar double"
    }
    if (has_extra && length(args_to_f) == 2L) {
      compare_types_passed_to_fn(node, args_to_f[[2L]], node$args[[9L]]$internal_type)
    }
  },
 group = "function_node", cpp_name = "etr::lbfgsb", valid_fn_context = TRUE
)
function_registry_global$add(
  name = "pso", num_args = c(8, 9), arg_names = c(NA, NA, NA, NA, NA, NA, NA, NA, NA),
  docu = paste0(
    "pso(f, lower, upper, ngen, npop, error_threshold, global, seed)\n",
    "pso(f, lower, upper, ngen, npop, error_threshold, global, seed, data)\n",
    "Particle-swarm optimisation (derivative-free). f: fn() taking a double ",
    "vector and returning a scalar double.\n",
    "lower/upper: scalar or length(npar) double (npar = length(lower)); ",
    "ngen/npop: scalar integer (>= 10 / >= 5); error_threshold: scalar double ",
    "(stop once the best error drops below it); global: scalar logical (use the ",
    "global best instead of the neighbourhood best for the social pull); ",
    "seed: scalar integer seeding pso's own Mersenne-Twister RNG.\n",
    "data is optional (any non-function, non-character value) and is passed to f ",
    "unchanged -- when given, f takes a second argument of that type.\n",
    "Returns the best parameter vector found."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    if (!(length(all_types) %in% c(8L, 9L))) {
      return("pso expects 8 or 9 arguments")
    }
    if (!inherits(all_types[[1L]], "fn_node")) {
      return("The first argument to pso has to be a function")
    }
    for (i in c(2L, 3L)) {
      bt <- all_types[[i]]
      ok <- inherits(bt, "pre_type_node") &&
        bt$get_base_type() == "double" &&
        bt$get_data_struct() %in% c("scalar", "vector")
      if (!ok) {
        return(sprintf(
          "Argument %d (%s) to pso has to be a scalar or vector double",
          i, if (i == 2L) "lower" else "upper"
        ))
      }
    }
    scalar_num <- function(t, bases) {
      inherits(t, "pre_type_node") && t$get_data_struct() == "scalar" &&
        t$get_base_type() %in% bases
    }
    if (!scalar_num(all_types[[4L]], c("double", "integer", "int"))) {
      return("The fourth argument (ngen) to pso has to be a scalar integer")
    }
    if (!scalar_num(all_types[[5L]], c("double", "integer", "int"))) {
      return("The fifth argument (npop) to pso has to be a scalar integer")
    }
    if (!scalar_num(all_types[[6L]], "double")) {
      return("The sixth argument (error_threshold) to pso has to be a scalar double")
    }
    if (!scalar_num(all_types[[7L]], c("logical", "bool"))) {
      return("The seventh argument (global) to pso has to be a scalar logical")
    }
    if (!scalar_num(all_types[[8L]], c("double", "integer", "int"))) {
      return("The eighth argument (seed) to pso has to be a scalar integer")
    }
    if (length(node$args) == 9L) {
      extra_type <- all_types[[9L]]
      if (inherits(extra_type, "fn_node")) {
        return("The ninth argument to pso (extra data passed to the function) cannot itself be a function")
      }
      if (inherits(extra_type, "pre_type_node") && extra_type$get_base_type() == "character") {
        return("The ninth argument to pso (extra data passed to the function) cannot be a character/string")
      }
    }
    t <- make_inferred_type("vector", "double", info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = function(node, vars_types_list, info_env) {
    # inline fn: the arg is the fn_node itself; named fn: infer() cached it as internal_type
    f <- node$args[[1L]]
    if (!inherits(f, "fn_node")) f <- f$internal_type
    if (!inherits(f, "fn_node")) return()
    args_to_f <- f$args_f
    ret_from_f <- f$return_type
    has_extra <- length(node$args) == 9L
    expected_n_args <- if (has_extra) 2L else 1L
    if (length(args_to_f) != expected_n_args) {
      node$error <- sprintf(
        "the function passed to pso has to accept exactly %d argument%s%s",
        expected_n_args, if (expected_n_args == 1L) "" else "s",
        if (has_extra) " (the parameter vector, then the extra data argument)" else ""
      )
    } else if (inherits(args_to_f[[1L]], "pre_type_node")) {
      atf <- args_to_f[[1L]]
      if (atf$get_base_type() != "double" || atf$get_data_struct() != "vector") {
        node$error <- "the function passed to pso has to accept a double vector as its argument"
      }
    }
    if (!inherits(ret_from_f, "pre_type_node")) {
      node$error <- "the function passed to pso has to return a scalar double"
    } else if (ret_from_f$get_base_type() != "double" ||
               ret_from_f$get_data_struct() != "scalar") {
      node$error <- "the function passed to pso has to return a scalar double"
    }
    if (has_extra && length(args_to_f) == 2L) {
      compare_types_passed_to_fn(node, args_to_f[[2L]], node$args[[9L]]$internal_type)
    }
  },
 group = "function_node", cpp_name = "etr::pso", deriv_possible = FALSE,
 valid_fn_context = TRUE
)
nuts_option_kinds <- c(max_treedepth = "int", target_accept = "double", step_size = "double",
                       adapt_mass = "logical", n_threads = "int")
function_registry_global$add(
  name = "nuts_options", num_args = 5, arg_names = names(nuts_option_kinds),
  defaults = list(max_treedepth = 10L, target_accept = 0.8, step_size = 1, adapt_mass = TRUE,
                  n_threads = 1L),
  docu = paste0(
    "nuts_options(max_treedepth = 10L, target_accept = 0.8, step_size = 1, adapt_mass = TRUE, ",
    "n_threads = 1L)\n",
    "Options for nuts; every argument is optional. max_treedepth: at most 2^max_treedepth ",
    "leapfrog steps per iteration. target_accept: mean acceptance the step size is tuned to ",
    "during warmup. step_size: initial step size (used as is when n_warmup = 0). adapt_mass: ",
    "estimate a diagonal mass matrix during warmup. n_threads: chains run on up to n_threads ",
    "threads; the draws do not depend on it."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    infer_solver_options(node, vars_list, info_env, function_registry, "nuts_options", nuts_option_kinds)
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::nuts_options", deriv_possible = TRUE
)
nuts_arg_names <- c("f", "theta0", "n_warmup", "n_samples", "n_chains", "seed", "options", "data")
function_registry_global$add(
  name = "nuts", num_args = c(7, 8), arg_names = nuts_arg_names,
  defaults = list(options = quote(nuts_options())),
  docu = paste0(
    "nuts(f, theta0, n_warmup, n_samples, n_chains, seed, options = nuts_options()[, data])\n",
    "No-U-Turn sampler (multinomial, diagonal mass matrix, Stan-like windowed warmup). ",
    "f: named fn taking a double vector (and optionally data) and returning the log ",
    "posterior density (up to a constant) as a scalar double; the gradient is computed ",
    "by reverse AD. A solver failure inside f (cvode, ida) counts as a divergent transition; ",
    "other errors stop the sampler. All chains start at theta0; chain k uses the seeds ",
    "seed + 2k and seed + 2k + 1.\n",
    "Returns a nuts_result with $draws (n_samples x n_chains x length(theta0) array, ",
    "warmup not included), $lp, $accept_stat, $treedepth, $n_leapfrog, $divergent ",
    "(n_samples x n_chains), $step_size (per chain) and $inv_metric (length(theta0) x n_chains)."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    all_types <- lapply(node$args, function(arg) {
      infer(arg, vars_list, info_env, function_registry)
    })
    if (!(length(all_types) %in% c(7L, 8L))) {
      return("nuts expects 7 or 8 arguments")
    }
    if (!inherits(all_types[[1L]], "fn_node")) {
      return("The first argument to nuts has to be a function")
    }
    t <- all_types[[2L]]
    if (!inherits(t, "pre_type_node") || t$get_data_struct() != "vector" || t$get_base_type() != "double") {
      return("nuts: theta0 (argument 2) has to be a double vector")
    }
    for (i in 3:6) {
      if (!is_scalar_of(all_types[[i]], c("double", "integer", "int"))) {
        return(sprintf("nuts: %s (argument %d) has to be a scalar integer", nuts_arg_names[[i]], i))
      }
    }
    if (!is_options_type(all_types[[7L]], "nuts_options")) {
      return("nuts: options (argument 7) has to be created by nuts_options()")
    }
    has_extra <- length(all_types) == 8L
    if (has_extra) {
      extra_type <- all_types[[8L]]
      if (inherits(extra_type, "fn_node")) {
        return("The data passed to nuts cannot itself be a function")
      }
      if (inherits(extra_type, "pre_type_node") && extra_type$get_base_type() == "character") {
        return("The data passed to nuts cannot be a character/string")
      }
    }
    err <- check_scalar_ad_fn(node, all_types[[1L]], has_extra, vars_list, info_env, function_registry, "nuts")
    if (!is.null(err)) return(err)
    bad <- unsafe_calls(all_types[[1L]], vars_list, function_registry)
    if (length(bad) > 0L) {
      return(sprintf("nuts: f calls %s, which cannot run in parallel (chains may run on several threads)",
        paste0("'", bad, "'", collapse = ", ")))
    }
    t <- info_env$known_types[["nuts_result"]]
    if (is.null(t)) return("Did not find the predefined type nuts_result")
    node$internal_type <- t
    t
  },
  check_fct = function(node, vars_types_list, info_env) check_hessian(node, 8L),
  group = "function_node", cpp_name = "etr::nuts", valid_fn_context = TRUE
)
# thread_safe = FALSE builtins reachable from fn, also through the fns it calls
unsafe_calls <- function(fn, vars_list, function_registry, seen = character(0)) {
  scope <- c(vars_list, fn$vars_types_list)
  # during the outer type inference fn$AST is still raw R code; it becomes a
  # node AST only when the inner function is transpiled
  used <- if (is.language(fn$AST)) all.names(fn$AST) else collect_used_fcts(fn$AST, scope)
  used <- unique(used)
  bad <- Filter(function(u) !function_registry$thread_safe(u), used)
  for (u in setdiff(used, seen)) {
    if (inherits(scope[[u]], "fn_node")) {
      bad <- c(bad, unsafe_calls(scope[[u]], vars_list, function_registry, c(seen, used)))
    }
  }
  unique(bad)
}

# shared by map and pmap; the data args start at first_data
infer_map_like <- function(node, types_of_args, info_env, name, first_data) {
    if (length(types_of_args) < first_data) {
      return(sprintf("Too less arguments to function %s. At least %d are required.", name, first_data))
    }
    if (!inherits(types_of_args[[1L]], "fn_node")) {
      return(sprintf("The first argument to %s has to be a function", name))
    }
    for (toa in types_of_args[-1L]) {
      err <- check_operand_type(toa, node, allow_collection = TRUE)
      if (!is.null(err)) return(err)
    }
    t <- types_of_args[[1L]]$return_type
    if (inherits(t, "pre_type_node")) {
      # f --> returns     --> wrapped in   --> status
      #       scalar      --> vector
      #       vector      --> matrix
      #       matrix      --> array
      #       array       --> array
      #       new_type    --> collection
      #       collection  --> collection   --> not supported. 
      #                                        Nested collections are not supported.
      #                                        But collections can be part of a new_type.
      #                                        Thus, the user can construct more complex data
      #                                        using this mechanism.

      if (t$get_data_struct() == "collection") {
        return(sprintf("%s does not support functions which return collections", name))
      }
      data_struct <- t$get_data_struct()
      if (data_struct == "scalar") {
        data_struct <- "vector" 
      } else if (data_struct == "vector") {
        data_struct <- "matrix"
      } else if (data_struct == "matrix") {
        data_struct <- "array"
      }
      t <- make_inferred_type(data_struct, t$get_base_type(), info_env$r_fct, info_env$real_type)
    } else if (inherits(t, "new_type_node")) {
      coll <- collection$new()
      coll$r_fct <- info_env$r_fct
      coll$real_type <- info_env$real_type
      coll$type <- t$name
      coll$element_type <- t
      ct <- pre_type_node$new(iterator = FALSE, type_decl = TRUE, fct_input = FALSE, error = NULL)
      ct$data_struct <- coll
      ct$r_fct <- info_env$r_fct
      ct$real_type <- info_env$real_type
      t <- ct
    } else {
      return(sprintf("fn %s returns unknown type %s", types_of_args[[1L]]$fct_name, class(t)))
    }
    # f takes one parameter per data arg: a scalar of that arg's base type, or
    # the element type when the data arg is a collection
    expect <- lapply(types_of_args[first_data:length(types_of_args)], function(ta) {
      if (inherits(ta, "pre_type_node") && ta$get_data_struct() == "collection") {
        ta$data_struct$element_type
      } else {
        list(data_struct = "scalar", base_type = ta$get_base_type())
      }
    })
    err <- check_functional_fn(types_of_args[[1L]], expect, name)
    if (!is.null(err)) return(err)
    fn <- types_of_args[[1L]]
    for (i in seq_along(fn$args_f)) {
      a <- fn$args_f[[i]]
      if (a$get_copy_or_ref() == "ref" && a$get_const_or_mut() != "const") {
        return(sprintf("%s: argument %d of %s is ref() and has to be const() as well", name, i, fn$fct_name))
      }
    }
    node$internal_type <- t
    return(t)
}

function_registry_global$add(
  name = "map", num_args = NA, arg_names = NA,
  docu = paste0(
    "map(f, x, ...)  # apply f element-wise over the given vectors; scalars broadcast.\n",
    "Result shape follows f's return type: scalar -> vector, vector -> matrix,\n",
    "matrix/array -> array (n as the last axis), new_type -> collection.\n",
    "f may not return a collection -- wrap it in a new_type."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    types_of_args <- lapply(node$args, function(x) {
      infer(x, vars_list, info_env, function_registry)
    })
    infer_map_like(node, types_of_args, info_env, "map", 2L)
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::map", valid_fn_context = TRUE
)
function_registry_global$add(
  name = "pmap", num_args = NA, arg_names = NA,
  docu = paste0(
    "pmap(f, ncores, x, ...)  # like map, but the elements are processed in parallel.\n",
    "ncores: scalar int or double, clamped to [1, number of cores].\n",
    "Worker i is pinned to logical CPU i; with hyperthreading two workers can share\n",
    "one physical core, so memory-heavy f may scale with about half of ncores.\n",
    "f may not call functions that use the R API (e.g. lbfgsb)."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    types_of_args <- lapply(node$args, function(x) {
      infer(x, vars_list, info_env, function_registry)
    })
    t <- infer_map_like(node, types_of_args, info_env, "pmap", 3L)
    if (is.character(t)) return(t)
    nc <- types_of_args[[2L]]
    if (!inherits(nc, "pre_type_node") || nc$get_data_struct() != "scalar" ||
        !nc$get_base_type() %in% c("int", "integer", "double")) {
      return("pmap: ncores (argument 2) has to be a scalar int or double")
    }
    bad <- unsafe_calls(types_of_args[[1L]], vars_list, function_registry)
    if (length(bad) > 0L) {
      return(sprintf("pmap: the mapped function calls %s, which cannot run in parallel",
        paste0("'", bad, "'", collapse = ", ")))
    }
    t
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::pmap", deriv_possible = FALSE,
  valid_fn_context = TRUE
)
function_registry_global$add(
  name = "Reduce", num_args = 2, arg_names = c(NA, NA),
  docu = "Reduce(f, x)  # left fold seeded with x[[1]]; f: fn(acc, elem) -> acc",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    types_of_args <- lapply(node$args, function(x) {
      infer(x, vars_list, info_env, function_registry)
    })
    if (length(types_of_args) != 2) {
      return("Reduce expects exactly two arguments: Reduce(f, x).")
    }
    if (!inherits(types_of_args[[1L]], "fn_node")) {
      return("The first argument to Reduce has to be a function")
    }
    seq_type <- types_of_args[[2L]]
    err <- check_operand_type(seq_type, node, "x", allow_collection = TRUE)
    if (!is.null(err)) return(err)
    # f(acc, elem): elem matches the sequence element; the accumulator's base
    # type is left open (folding ints into a double accumulator is fine)
    if (seq_type$get_data_struct() == "collection") {
      el <- seq_type$data_struct$element_type
      expect <- list(el, el)
    } else {
      expect <- list(
        list(data_struct = "scalar", base_type = NULL),
        list(data_struct = "scalar", base_type = seq_type$get_base_type())
      )
    }
    err <- check_functional_fn(types_of_args[[1L]], expect, "Reduce")
    if (!is.null(err)) return(err)
    # acc = f(acc, e): the return type must match the accumulator (first) argument
    ret <- types_of_args[[1L]]$return_type
    acc <- types_of_args[[1L]]$args_f[[1L]]
    acc_ok <-
      (inherits(ret, "new_type_node") && inherits(acc, "new_type_node") && identical(ret$name, acc$name)) ||
      (inherits(ret, "pre_type_node") && inherits(acc, "pre_type_node") &&
        ret$get_data_struct() == acc$get_data_struct() &&
        same_base_type(ret$get_base_type(), acc$get_base_type()))
    if (!acc_ok) {
      return(sprintf(
        "Reduce: the function %s has to return the same type as its accumulator (first) argument",
        types_of_args[[1L]]$fct_name
      ))
    }
    t <- ret
    if (inherits(t, "R6")) t <- t$clone(deep = TRUE)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::reduce", valid_fn_context = TRUE
)
function_registry_global$add(
  name = "Filter", num_args = 2, arg_names = c(NA, NA),
  docu = "Filter(f, x)  # keep elements of vector x for which f(elem) is TRUE",
  infer_fct = function(node, vars_list, info_env, function_registry) {
    types_of_args <- lapply(node$args, function(x) {
      infer(x, vars_list, info_env, function_registry)
    })
    if (length(types_of_args) != 2) {
      return("Filter expects exactly two arguments: Filter(f, x).")
    }
    if (!inherits(types_of_args[[1L]], "fn_node")) {
      return("The first argument to Filter has to be a function")
    }
    x_type <- types_of_args[[2L]]
    err <- check_operand_type(x_type, node, "x", allow_collection = TRUE)
    if (!is.null(err)) return(err)
    if (x_type$get_data_struct() != "vector") {
      return(sprintf("Filter only supports vectors (collections are not supported yet) in: %s", node$stringify()))
    }
    err <- check_functional_fn(
      types_of_args[[1L]],
      list(list(data_struct = "scalar", base_type = x_type$get_base_type())),
      "Filter"
    )
    if (!is.null(err)) return(err)
    ret <- types_of_args[[1L]]$return_type
    if (!inherits(ret, "pre_type_node") || ret$get_data_struct() != "scalar" ||
      !(ret$get_base_type() %in% c("logical", "bool"))) {
      return(sprintf("Filter: the predicate %s has to return a logical scalar",
        types_of_args[[1L]]$fct_name))
    }
    t <- make_inferred_type("vector", x_type$get_base_type(), info_env$r_fct, info_env$real_type)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::filter", valid_fn_context = TRUE
)
function_registry_global$add(
  name = "apply", num_args = 3, arg_names = c(NA, NA, NA),
  docu = paste0(
    "apply(f, MARGIN, x)  # note: function first, unlike base R's apply(X, MARGIN, FUN).\n",
    "x: matrix; MARGIN: 1 (rows) or 2 (columns); f: fn(vec) -> scalar or vector.\n",
    "f -> scalar gives a length-(n slices) vector; f -> vector of length k gives a\n",
    "k x (n slices) matrix (f's result dimension first, as in R)."
  ),
  infer_fct = function(node, vars_list, info_env, function_registry) {
    types_of_args <- lapply(node$args, function(x) {
      infer(x, vars_list, info_env, function_registry)
    })
    if (length(types_of_args) != 3) {
      return("apply expects exactly three arguments: apply(f, MARGIN, x).")
    }
    if (!inherits(types_of_args[[1L]], "fn_node")) {
      return("The first argument to apply has to be a function")
    }
    m_type <- types_of_args[[2L]]
    if (is.character(m_type)) return(m_type)
    if (!inherits(m_type, "pre_type_node") ||
      !(m_type$get_data_struct() %in% c("scalar", "vector")) ||
      !(m_type$get_base_type() %in% c("integer", "int", "double", "numeric"))) {
      return(sprintf("The second argument (MARGIN) to apply has to be an integer or double in: %s", node$stringify()))
    }
    x_type <- types_of_args[[3L]]
    err <- check_operand_type(x_type, node, "x", allow_collection = TRUE)
    if (!is.null(err)) return(err)
    if (x_type$get_data_struct() != "matrix") {
      return(sprintf("The third argument to apply has to be a matrix in: %s", node$stringify()))
    }
    rt <- types_of_args[[1L]]$return_type
    if (!inherits(rt, "pre_type_node")) {
      return("The function passed to apply has to return a scalar or a vector")
    }
    ds <- rt$get_data_struct()
    if (ds == "scalar") {
      t <- make_inferred_type("vector", rt$get_base_type(), info_env$r_fct, info_env$real_type)
    } else if (ds == "vector") {
      t <- make_inferred_type("matrix", rt$get_base_type(), info_env$r_fct, info_env$real_type)
    } else {
      return(sprintf("The function passed to apply has to return a scalar or a vector, got %s", ds))
    }
    err <- check_functional_fn(
      types_of_args[[1L]],
      list(list(data_struct = "vector", base_type = x_type$get_base_type())),
      "apply"
    )
    if (!is.null(err)) return(err)
    node$internal_type <- t
    return(t)
  },
  check_fct = mock,
  group = "function_node", cpp_name = "etr::apply", valid_fn_context = TRUE
)
