library(miniUI)
library(tidyfs)
library(tidyq2)


#' Preview what the answer form would look like in the survey.
#' @param form Character(1) form name.
#' @param survey Character(1) survey name.
#' @param researcher Character(1) researcher name.
#' @param project Character(1) project name.
#' @importFrom miniUI miniPage gadgetTitleBar miniContentPanel
#' @importFrom shiny uiOutput reactive observeEvent stopApp runGadget req
#' @importFrom dplyr filter pull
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
