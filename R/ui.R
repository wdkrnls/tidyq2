

#' Most arguments are either going to be a character, a number, or a logical.
#' @param x Vector.
#' @return Vector with probably the right type.
type_convert = function(x) {
  if(length(x) == 0) {
    return(x)
  }
  y = suppressWarnings(try(as.numeric(x), silent = TRUE))
  z = suppressWarnings(try(as.logical(x), silent = TRUE))
  if(all(x %in% c("TRUE", "FALSE"))) {
    return(z)
  }
  if(all(!is.na(y))) {
    return(y)
  }
  x
}

#' Construct the shiny interface to be displayed.
#'
#' TODO:
#'
#' This should be namespaced. Possibly with part__ to keep
#' it clear of collisions from other shiny things. The alternative
#' is that I create crazy prefixes for everything else.
#'
#' @param form Character(1) survey form name.
#' @param identifier Character(1) part of the form.
#' @param forms Data Frame of all forms.
#' @param prefix Character(1) prefix for identifier to prevent collisions with
#'   other parts of the shiny app.
#' @importFrom dplyr filter select arrange
#' @importFrom magrittr %>%
#' @export
build_interface = function(form, identifier, forms, prefix = "part__") {
  stopifnot(length(unique(identifier)) == 1,
            grepl(pattern = "^[a-z_]+[a-z0-9_]+$", x = identifier))
  fm = form
  dframe = forms %>%
    filter(form == fm, part == identifier) %>%
    select(-form, -part) %>%
    arrange(parameter, order)

  err_msg = paste("The question form was not found:", form)
  do.call(stopifnot, setNames(list(nrow(dframe) > 0), err_msg))

  # Extract the interface
  iface = dframe %>%
    pull(interface) %>%
    first()

  ifun = try(get(iface), silent = TRUE)
  err_msg = paste("The interface does not exist:", iface)
  do.call(stopifnot, setNames(list(is.function(ifun)), err_msg))

  # Get the required parameters
  params = dframe %>%
    select(-interface) %>%
    split(f = as.factor(.$parameter)) %>%
    lapply(function(p) {
      x = p$setting
      type_convert(x)
    })

  fun_call(ifun, c(list(inputId = paste0(prefix, identifier)), params))
}

#' Tell the respondent with respect to what subject to address the question.
#' @param x Character subject name.
#' @param phrasing Character(1) template for giving phrasing.
#' @return Character(1).
#' @importFrom glue glue
#' @seealso \code{\link{subject_framings}}, \code{\link{subject_framings_data}}
#' @export
in_context = function(x, phrasing = "What is the most appropriate answer for {subject} to the question:") {
  if(is.na(x) || length(x) == 0 || missing(x) || is.null(x)) {
    return("Please first select one or more subjects to answer questions about!")
  }
  glue(phrasing, subject = x)
}


#' Preview what the answer form would look like in the survey.
#' @param form Character(1) form name.
#' @param survey Character(1) survey name.
#' @param researcher Character(1) researcher name.
#' @param project Character(1) project name.
#' @importFrom miniUI miniPage gadgetTitleBar miniContentPanel
#' @importFrom shiny uiOutput reactive observeEvent stopApp runGadget req
#' @importFrom dplyr filter pull
#' @importFrom tidyfs set_tidy_project tidy_project
#' @export
preview_answer_form <- function(form, survey, researcher = tidy_researcher(), project = tidy_project()) {
  old = set_tidy_project(project)
  on.exit(set_tidy_project(old))
  ui = miniPage(
    gadgetTitleBar("Answer Form Preview"),
    miniContentPanel(
      list(uiOutput("show_interface"))
    )
  )

  fm = form
  server = function(input, output, session) {
    answer_form = reactive({
      survey_answer_forms(survey = survey, researcher = researcher, project = project)
    })


    form_parts = reactive({
      forms = answer_form()
      stopifnot("You haven't yet defined any answer forms for this survey!" = nrow(forms) > 0)
      stopifnot("The requested form doesn't exist for this survey!" = fm %in% unique(forms$form))
      forms %>%
        filter(form == fm) %>%
        pull(part) %>%
        unique()
    })

    output$show_interface = renderUI({
      forms = answer_form()
      parts = form_parts()
      stopifnot("The supplied form doesn't seem to have any parts!" = length(parts) > 0)
      req(forms, parts)
      lapply(parts, function(part) build_interface(form, part, forms))
    })

    # When the Done button is clicked, return a value
    observeEvent(input$done, {
      stopApp("Finished!")
    })
  }

  runGadget(ui, server)
}

#' Function which splits the data into two parts:
#'
#' 1. the part you want to look at
#' 2. the part you don't want to look at
#'
#' @param data Data Frame.
#' @param focus Character(1) column name.
#' @param value Character(1)
#' @return List(2) of data frames.
data_split = function(data, focus, value) {
  stopifnot(is.null(focus) || focus %in% names(data),
            is.null(value) || value %in% data[[focus]])
  if(is.null(focus) && is.null(value)) {
    return(
      list(looking = data,
           keeping = data[NULL,,drop=FALSE]))
  }
  x = if(is.null(value)) {
    data[[focus]]
  } else {
    data[[focus]] == value
  }
  look = data[x,,drop=FALSE]
  rem = data[!x,,drop=FALSE]
  list(looking = look, keeping = rem, index = which(x))
}

#' Edit a data table and return the result.
#' @param data Data Frame.
#' @param focus Character which identifies rows to focus on. Otherwise NULL.
#' @importFrom miniUI miniPage gadgetTitleBar miniContentPanel
#' @importFrom shiny uiOutput reactive observeEvent stopApp runGadget req
#' @importFrom tibble as_tibble
#' @importFrom dplyr bind_rows c_across filter rowwise ungroup mutate add_row
#' @importFrom excelR excelOutput renderExcel excelTable excel_to_R
#' @export
edit_data <- function(data, focus = NULL, value = NULL, add_observations = TRUE) {
  hold = data_split(data, focus, value)
  ui = miniPage(
    gadgetTitleBar("Data Editor"),
    miniContentPanel(
      list(excelOutput("table"))
    )
  )

  show_data = hold$looking
  if(nrow(show_data) == 0 && add_observations) {
    show_data <- show_data %>% add_row()
  }
  server = function(input, output, session) {
    output$table = renderExcel({
      if(!add_observations) {
        suppressMessages(suppressWarnings(excelTable(data = show_data,
                                                     search=TRUE,
                                                     allowDeleteRow = FALSE,
                                                     allowInsertRow = FALSE,
                                                     allowDeleteColumn = FALSE,
                                                     allowInsertColumn = FALSE)))
      } else {
        suppressMessages(suppressWarnings(excelTable(data = show_data,
                                                     search=TRUE,
                                                     allowDeleteRow = TRUE,
                                                     allowInsertRow = TRUE,
                                                     allowDeleteColumn = FALSE,
                                                     allowInsertColumn = FALSE)))
      }

    })
    observeEvent(input$done, {
      stopApp({
        out = as_tibble(excel_to_R(input$table))
        if(!add_observations) {
          data[hold$index,] <- out
          data
        } else {
          bind_rows(mutate(out, across(everything(), as.character)),
                    mutate(hold$keeping, across(everything(), as.character))) %>%
            rowwise() %>%
            filter(all(not_empty(c_across(everything())))) %>%
            ungroup() %>%
            match_types(data, .)
        }
      })
    })
  }

  runGadget(ui, server)
}
