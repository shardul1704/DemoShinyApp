normalize_names <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  x
}

make_safe_id <- function(x) {
  x <- gsub("[^A-Za-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  if (identical(x, "")) {
    x <- "var"
  }
  x
}

normalize_dictionary <- function(dict) {
  names(dict) <- normalize_names(names(dict))
  required <- c(
    "var", "title", "var_type", "super_category", "category",
    "detail_1", "detail_2", "detail_3", "present"
  )
  missing <- setdiff(required, names(dict))
  if (length(missing) > 0) {
    stop(sprintf(
      "Data dictionary missing required columns: %s",
      paste(missing, collapse = ", ")
    ))
  }

  dict$present <- ifelse(tolower(as.character(dict$present)) == "yes", "Yes", "No")
  dict
}

validate_dictionary_vars <- function(dict, data) {
  present_vars <- dict$var[dict$present == "Yes"]
  missing_vars <- setdiff(present_vars, names(data))
  if (length(missing_vars) > 0) {
    warning(sprintf(
      "Variables marked present but missing in dataset: %s",
      paste(missing_vars, collapse = ", ")
    ))
    dict$present[dict$var %in% missing_vars] <- "No"
  }
  dict
}

coerce_dataset <- function(data) {
  if (!is.data.frame(data)) {
    stop("Dataset must be a data.frame-like object.")
  }

  out <- as.data.frame(data, stringsAsFactors = FALSE)
  type_map <- setNames(character(length(out)), names(out))

  for (col in names(out)) {
    vec <- out[[col]]

    if (inherits(vec, "Date") || inherits(vec, "POSIXct") || inherits(vec, "POSIXlt")) {
      out[[col]] <- as.Date(vec)
      type_map[[col]] <- "date"
    } else if (is.numeric(vec) || is.integer(vec)) {
      vec <- as.numeric(vec)
      vec[is.na(vec)] <- -1
      out[[col]] <- vec
      type_map[[col]] <- "continuous"
    } else {
      vec <- as.character(vec)
      uniq <- unique(vec)
      n_unique <- length(uniq)
      if (n_unique < 20) {
        out[[col]] <- factor(vec, exclude = NULL)
      } else {
        out[[col]] <- vec
      }
      type_map[[col]] <- "categorical"
    }
  }

  list(data = out, type_map = type_map)
}

label_missing <- function(vec, missing_value = NA) {
  out <- as.character(vec)
  if (is.na(missing_value)) {
    missing_idx <- is.na(vec) | is.na(out)
    out[missing_idx] <- "Missing/NA"
  } else {
    out[is.na(vec) | vec == missing_value] <- "Missing/NA"
  }
  out
}

filter_categorical <- function(vec, selected) {
  if (is.null(selected)) {
    return(rep(TRUE, length(vec)))
  }
  if (length(selected) == 0) {
    return(rep(FALSE, length(vec)))
  }
  include_missing <- "Missing/NA" %in% selected
  selected_clean <- setdiff(selected, "Missing/NA")
  keep <- vec %in% selected_clean
  if (include_missing) {
    keep <- keep | is.na(vec) | is.na(as.character(vec))
  }
  keep
}

filter_date <- function(vec, rng, include_missing) {
  if (is.null(rng) || length(rng) != 2 || any(is.na(rng))) {
    return(rep(TRUE, length(vec)))
  }
  rng <- as.Date(rng)
  keep <- !is.na(vec) & vec >= rng[1] & vec <= rng[2]
  if (isTRUE(include_missing)) {
    keep <- keep | is.na(vec)
  }
  keep
}

apply_global_filters <- function(data, filters) {
  if (is.null(filters) || length(filters) == 0) {
    return(data)
  }
  keep <- rep(TRUE, nrow(data))
  for (var in names(filters)) {
    if (!var %in% names(data)) {
      next
    }
    filter_def <- filters[[var]]
    if (is.null(filter_def) || is.null(filter_def$value)) {
      next
    }
    if (filter_def$type == "continuous") {
      rng <- filter_def$value
      if (length(rng) == 2) {
        keep <- keep & data[[var]] >= rng[1] & data[[var]] <= rng[2]
      }
    } else if (filter_def$type == "categorical") {
      keep <- keep & filter_categorical(data[[var]], filter_def$value)
    } else if (filter_def$type == "date") {
      keep <- keep & filter_date(data[[var]], filter_def$value, filter_def$include_missing)
    }
  }
  data[keep, , drop = FALSE]
}

prepare_crosstab_data <- function(data, vars, type_map) {
  out <- data[, vars, drop = FALSE]
  for (var in vars) {
    vec <- out[[var]]
    if (!is.null(type_map[[var]]) && type_map[[var]] == "continuous") {
      vec <- ifelse(vec == -1, NA, vec)
    }
    out[[var]] <- label_missing(vec)
  }
  out
}

build_crosstab_df <- function(data, row_vars, col_var, type_map) {
  if (length(row_vars) == 0 || is.null(col_var) || !nzchar(col_var)) {
    return(NULL)
  }
  use_vars <- unique(c(row_vars, col_var))
  data_for_tab <- prepare_crosstab_data(data, use_vars, type_map)
  tbl <- table(data_for_tab[, use_vars, drop = FALSE], useNA = "ifany")
  df <- as.data.frame(tbl, stringsAsFactors = FALSE)
  names(df) <- c(row_vars, col_var, "n")
  total <- sum(df$n)
  df$percent <- if (total > 0) round(100 * df$n / total, 2) else 0
  df
}
