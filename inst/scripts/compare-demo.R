# is there a difference between other and demo project survey structures?

# my hypothesis is that there is because one works and the other doesn't

library(waldo)

survey_paths = function(project_name, survey) {
  with_project(project_name)({
    table_paths(exclude = c("submissions", "header"),
                table_index = index_tables(location = file.path("shiny/survey", survey),
                                           owner = user()))
  })
}

column_counts = function(paths) {
  full = vapply(paths, function(path) table_path(basename(path), dirname(path), user()), "")
  table_columns(full)
}

compare(survey_column_names("other", "name"), survey_column_names("demo"))
