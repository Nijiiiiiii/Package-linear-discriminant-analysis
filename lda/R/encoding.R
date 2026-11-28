# ENCODING ohe
#

# Two functions:
#   encoding_fit()       -> used in fit(), learns the encoding
#   encoding_transform() -> used in predict(), repeats the same encoding


# Learn the encoding and apply it to the training data.
# X: data frame. method: "OHE" only for now.
# reference: optional, the level to remove for a variable, e.g. list(type = "flat")
# Returns: list(X = encoded matrix, spec = what we learned)
encoding_fit <- function(X, method = "OHE", reference = NULL) {

  method <- match.arg(method, c("OHE", "DISQUAL"))
  if (method == "DISQUAL") {
    stop("Encoding 'DISQUAL' is not implemented yet. Please use 'OHE'.",
         call. = FALSE)
  }

  # check the input
  if (!is.data.frame(X)) {
    stop("'X' must be a data frame.", call. = FALSE)
  }
  if (is.null(colnames(X)) || anyDuplicated(colnames(X))) {
    stop("'X' must have unique column names.", call. = FALSE)
  }

  # a column is qualitative if it is not numeric
  is_quali <- vapply(X, function(col) !is.numeric(col), logical(1))

  levels_list <- list()      # levels of each qualitative variable
  reference_list <- list()   # level removed for each qualitative variable
  dropped <- character(0)    # variables we remove

  for (v in names(X)[is_quali]) {
    f <- as.factor(X[[v]])
    lv <- levels(droplevels(f))

    # only one level: useless, and it breaks the matrix
    if (length(lv) < 2) {
      dropped <- c(dropped, v)
      next
    }

    # reference level: given by the user, or the first one
    ref <- if (!is.null(reference[[v]])) as.character(reference[[v]]) else lv[1]
    if (!ref %in% lv) {
      stop(sprintf("Reference level '%s' not found in variable '%s'.", ref, v),
           call. = FALSE)
    }

    levels_list[[v]] <- lv
    reference_list[[v]] <- ref
  }

  if (length(dropped) > 0) {
    warning("Constant qualitative variable(s) removed: ",
            paste(dropped, collapse = ", "), call. = FALSE)
  }

  # save everything needed to redo the same encoding later
  kept_vars <- setdiff(names(X), dropped)
  spec <- list(
    method = method,
    variables = kept_vars,
    numeric = kept_vars[!kept_vars %in% names(levels_list)],
    levels = levels_list,
    reference = reference_list,
    dropped = dropped
  )

  encoded <- encoding_transform(X, spec)

  spec$columns <- colnames(encoded)
  # original variable of each encoded column (for summary and variable selection)
  spec$origin <- encoding_origin(spec)

  list(X = encoded, spec = spec)
}


# Apply an encoding that was already learned.
# Used in fit() and predict(), so the columns are always the same.
encoding_transform <- function(X, spec) {

  if (!is.data.frame(X)) {
    stop("'X' must be a data frame.", call. = FALSE)
  }

  # every variable from fit() must be present
  missing_cols <- setdiff(spec$variables, names(X))
  if (length(missing_cols) > 0) {
    stop("Missing variable(s) in the data: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  n <- nrow(X)
  blocks <- list()

  for (v in spec$variables) {
    col <- X[[v]]

    if (v %in% spec$numeric) {
      # numeric: keep it, just check the type
      if (!is.numeric(col)) {
        stop(sprintf("Variable '%s' must be numeric (it was numeric in fit()).",
                     v), call. = FALSE)
      }
      m <- matrix(as.numeric(col), ncol = 1, dimnames = list(NULL, v))

    } else {
      # qualitative: one 0/1 column per level, except the reference
      col <- as.character(col)
      if (anyNA(col)) {
        stop(sprintf("Variable '%s' contains missing values.", v), call. = FALSE)
      }

      lv <- spec$levels[[v]]

      # a new level cannot be encoded
      new_levels <- setdiff(unique(col), lv)
      if (length(new_levels) > 0) {
        stop(sprintf("Variable '%s' has unknown level(s): %s. Known levels: %s.",
                     v, paste(new_levels, collapse = ", "),
                     paste(lv, collapse = ", ")),
             call. = FALSE)
      }

      kept_levels <- setdiff(lv, spec$reference[[v]])
      m <- vapply(kept_levels, function(l) as.numeric(col == l), numeric(n))
      m <- matrix(m, nrow = n,
                  dimnames = list(NULL, paste0(v, "_", kept_levels)))
    }

    blocks[[v]] <- m
  }

  # glue all the columns together
  out <- do.call(cbind, unname(blocks))
  if (is.null(out)) out <- matrix(numeric(0), nrow = n, ncol = 0)
  rownames(out) <- rownames(X)
  out
}


# Original variable of each encoded column.
# Example: "type_house" comes from "type", "age" comes from "age".
encoding_origin <- function(spec) {
  origin <- character(0)
  for (v in spec$variables) {
    if (v %in% spec$numeric) {
      origin[v] <- v
    } else {
      kept_levels <- setdiff(spec$levels[[v]], spec$reference[[v]])
      origin[paste0(v, "_", kept_levels)] <- v
    }
  }
  origin
}
