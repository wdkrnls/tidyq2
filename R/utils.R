

#' Test whether the R package is installed.
#' @param Character(1) R package name.
#' @return Logical(1).
is_installed = function(x) {
  stopifnot(length(x) == 1, is.character(x))
  nzchar(system.file(package = x))
}

#' Create a valid table name given a file path.
#' @param ... Path arguments like in \code{file.path}
#' @return Character(1).
db_valid_path_name = function(...) {
  paste0("[", file.path(...), "]")
}

#' Pull the unique elements of a column in sorted order.
#'
#' If that column is present in multiple tables, handle that as a special case.
#' @param data Data Frame.
#' @param col_name Character(1).
#' @return Vector.
#' @importFrom dplyr pull
#' @importFrom magrittr %>%
pull_unique = function(data, col_name) {
  stopifnot(is.data.frame(data) ||
              (is.list(data) && all(unlist(Map(function(x) {
                  is.data.frame(x) && col_name %in% names(x)
    }, data)))),
            length(col_name) == 1, is.character(col_name))
  nm = col_name
  if(is.data.frame(data)) {
    data %>%
      pull(col_name) %>%
      unique() %>%
      sort()
  } else {
    sort(unique(unlist(lapply(data, pull_unique, col_name = nm))))
  }
}

#' Pull data from a table in order of quantified priority if available.
#'
#' @param data Data Frame.
#' @param priority Data Frame is taken from \code{study_priorities}.
#' @param col_name Character(1).
#' @param fill_in_missing Function to fill in missing priorities.
#' @importFrom dplyr left_join mutate arrange pull desc pull
#' @importFrom magrittr %>%
#' @return Vector.
pull_prioritized = function(data, priority, col_name,
                            fill_in_missing = function(x) min(x, na.rm = TRUE)/2) {
  stopifnot(is.data.frame(data), is.data.frame(priority),
            length(col_name) == 1, is.character(col_name))
  join_by = unique(c("study", col_name))
  stopifnot(all(join_by %in% names(data)),
            all(join_by %in% names(priority)))
  data %>%
    left_join(priority, by = join_by) %>%
    mutate(priority = ifelse(is.na(priority), fill_in_missing(priority), priority)) %>%
    arrange(desc(priority), col_name) %>%
    pull(col_name) %>%
    unique()
}


#' Call function like \code{do.call} but be less picky about arguments.
#' @param fun Function.
#' @param arguments List.
#' @return Whatever the function returns.
fun_call = function(fun, arguments) {
  stopifnot(inherits(fun, "function"), is.list(arguments))
  nmfun = names(formals(fun))
  nmarg = names(arguments)
  stopifnot(!is.null(nmarg), all(nmarg != ""))
  do.call(fun, arguments[nmarg %in% nmfun])
}

#' Test whether the string could be cast to a number.
#' @param x Character.
#' @return Logical.
str_is_numeric = function(x) {
  suppressWarnings(!is.na(as.numeric(x)))
}

#' Test whether the string could be cast to an integer.
#' @param x Character.
#' @return Logical.
str_is_integer = function(x) {
  str_is_numeric(x) & as.numeric(x) %% 1 == 0
}

#' Replace existing values with alternatives from another table.
#' @param x Data Frame.
#' @param y Data Frame.
#' @param by Character.
#' @importFrom dplyr anti_join semi_join bind_rows
#' @return Data Frame.
replacing_join = function(x, y, by) {
  stopifnot(all(names(x) == names(y)))
  dropped = anti_join(x, select(y, by), by)
  added   = semi_join(y, x, by)
  bind_rows(dropped, added)
}

#' This is a variant of seq_along where there are groupings.
#' @param x Vector.
#' @param by Character.
#' @importFrom dplyr group_by mutate ungroup pull
#' @importFrom magrittr %>%
#' @importFrom tibble tibble
seq_along_name = function(x, by = names(x)) {
  tibble(value = as.character(x), name = as.character(by)) %>%
    group_by(name) %>%
    mutate(order = row_number()) %>%
    ungroup() %>%
    pull(order)
}

#' Test that the elements of a vector are not empty.
#' @param x Vector.
#' @return Logical
not_empty = function(x) {
  stopifnot(is.atomic(x))
  !is.na(x) & x != "" & !is.nan(x)
}

#' Convert the output of edit table to match the input table instead of being
#' all characters.
#'
#' This creates a new data frame with the contents of B but the the types of A.
#' @param a Data Frame.
#' @param b Data Frame.
#' @return Data Frame
#' @importFrom tibble as_tibble
#' @export
match_types = function(a, b) {
  stopifnot(all(names(a) == names(b)))
  xs = lapply(names(a), function(x) {
    match.fun(paste0("as.", class(a[[x]])))(b[[x]])
  })
  as_tibble(as.data.frame(setNames(xs, names(a))))
}


#' Test whether a table exists within the system.
#' @param path Character(1) path to table.
#' @param project Character(1) tidy project name.
#' @param owners Character project owners.
#' @param extension Character(1) extension to search for.
#' @importFrom tidyfs table_exists
#' @return Logical whether or not the supplied path exists on the file system.
#' @export
survey_table_exists = function(survey, path, project = tidy_project(), owners = project_users(project), extension = tidyfs_globals$tidy_table_ext) {
  path <- file.path("shiny/survey", survey, path)
  table_exists(path = path, project = project, owners = owners, extension = extension)
}
