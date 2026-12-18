

#' #' tidyq2: A package for establishing a grammar of questioning
#'
#' The tidyq2 package creates a useable language for describing experimentation.
#'
#' @section TidyQ2 functions:
#'
#' The functions in this package are centered around creating surveys, retrieving them,
#' and deploying a shiny app for serving them.
#'
#' @docType package
#' @name tidyq2
NULL

#' Global variable environment specific to tidyfs
#' @export
tidyq2_globals <- new.env()

assign("required_tables",
       value =
        c("aspects",            # aspects and descriptions
          "subject/aspects",    # aspects belonging to types
          "studied/aspects",    # aspects investigated in a study
          "events",             # events and descriptions
          "studied/events",     # events actually used in studies
          "subject/events",     # events belonging to aspects
          "studies",            # studies and descriptions
          "questions",          # questions to ask and their aspects
          "studied/subjects",   # studied subjects and their types
          "studied/situations", # studied types and their situations
          "studied/priorities", # priorities for displaying questions
          "subject/types",      # types and their descriptions
          "subject/framings",   # how subjects of type are referred to
          "answer/forms"),      # where answers are written.
       envir = tidyq2_globals)

assign("default_arrangement",
       value = c("type", "subject", "question", "situation", "aspect", "event"),
       envir = tidyq2_globals)

names(tidyq2_globals$default_arrangement) <- c("Type", "Question", "Subject", "Situation", "Aspect", "Observation")

assign("valid_categories",
       value = c("study", "question", "subject", "type", "aspect", "situation", "event"),
       envir = tidyq2_globals)


#' Set the selected tidy researcher.
#'
#' This researcher has laid out the surveys currently of interest.
#' @param x Character(1).
#' @return Nothing
#' @export
set_tidy_researcher = function(x = user()) {
  assign("researcher", x, envir = tidyq2_globals)
}

set_tidy_researcher("u000001")

#' Get the currently selected researcher who has prepared a survey. You can set
#' this with \code{set_tidy_researcher}.
#' @return Nothing.
#' @export
tidy_researcher = function() {
  get("researcher", envir = tidyq2_globals)
}
