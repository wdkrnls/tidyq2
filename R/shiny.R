

# Put the app here so that the code is easy to find.
# library(shiny)
# library(shinyWidgets)
# library(sortable) # to prioritize
# library(shinyjs) # to click on actionButtons

#' TidyQ2 user interface.
#' @importFrom stringr str_extract
#' @importFrom shiny fluidPage titlePanel sidebarLayout sidebarPanel fluidRow column
#'   uiOutput mainPanel hr conditionalPanel actionButton textAreaInput
#' @importFrom shinyjs click useShinyjs
#' @importFrom shinyhelper helper
#' @importFrom magrittr %>%
tidyq2_interface = function(shiny_header = identity) {
  fluidPage(title = "Tidy Prioritized Questions",
    titlePanel(shiny_header("Prioritized Questions")),
    useShinyjs(),
    sidebarLayout(
      sidebarPanel(width = 4,
                   fluidRow(column(width = 4, uiOutput("project")),
                            column(width = 4, uiOutput("researcher")),
                            column(width = 4, uiOutput("survey"))),
                   uiOutput("studies"),
                   uiOutput("recommended_priorities"),
                   uiOutput("prioritizing"),
                   uiOutput("remaining_priorities"),
                   # uiOutput("lucky_priorities"),
                   uiOutput("event_priorities"),
                   uiOutput("aspect_priorities"),
                   uiOutput("situation_priorities"),
                   uiOutput("type_priorities"),
                   uiOutput("arrangement_priorities"),
                   uiOutput("question_priorities"),
                   uiOutput("subject_priorities")
                   ),
      mainPanel(width = 8,
                uiOutput("posed_question"),
                hr(),
                uiOutput("answer"),
                conditionalPanel(
                  condition = "input.feedback_requested % 2 != 0",
                  textAreaInput("feedback",
                                label = "Please provide some feedback about this question to include with your submission:",
                                width = "100%") %>%
                    helper(content = "feedback")
                ),
                hr(),
                fluidRow(textOutput("num_questions", inline = TRUE),
                         actionButton("prev", "Back"),
                         actionButton("skip", "Skip"),
                         actionButton("submit", "Submit", width = 300),
                         actionButton("feedback_requested", label = "Feedback", width = 200)) %>%
                  helper(content = "question_navigation"),
             #   tableOutput("questions_stack_table")
                )))
}

#' Instantiate the tidyq2 server.
#' @param input Shiny input variable expected by \code{shinyApp}.
#' @param output Shiny output variable expected by \code{shinyApp}.
#' @param session Shiny session variable expected by \code{shinyApp}.
#' @importFrom shiny reactive req numericInput checkboxInput selectInput isTruthy conditionalPanel renderUI renderTable h2 h3 h4
#'   actionButton observeEvent reactiveVal textOutput renderText HTML
#' @importFrom sortable bucket_list rank_list add_rank_list
#' @importFrom shinyWidgets multiInput pickerInput updateMultiInput
#' @importFrom dplyr pull filter inner_join slice
#' @importFrom magrittr %>%
#' @importFrom glue glue_data
#' @importFrom tidyfs user tidy_project_list
#' @importFrom shinyhelper observe_helpers helper
tidyq2_server = function(blessed_projects = tidy_project_list()) {
  function(input, output, session) {

    observe_helpers(withMathJax = TRUE, help_dir = system.file("docs", package = "tidyq2"))
    current_project = reactive({
      input$project
    })
    current_survey = reactive({
      input$survey
    })

    current_researcher = reactive({
      input$researcher
    })

    current_study = reactive({
      input$study
    })

    available_projects = reactive({
       available_survey_table() %>%
         pull(project) %>%
         unique()
    })

    available_researchers = reactive({
      proj = current_project()
      req(proj)
      available_survey_table() %>%
        filter(project == proj) %>%
        pull(owner)
    })

    available_survey_table = reactive({
      # TODO: currently fails for my demo. Why?
      ps = intersect(tidy_project_list(), blessed_projects)
      stopifnot(length(ps) > 0)
      complete_surveys_across_all_projects(ps)
    })

    available_surveys = reactive({
      proj = current_project()
      rscr = current_researcher()
      req(proj, rscr)
      available_survey_table() %>%
        filter(project == proj, owner == rscr) %>%
        pull(survey) %>%
        setNames(standard_rename(.))
    })

    available_studies = reactive({
      srvy = current_survey()
      rschr = current_researcher()
      proj = current_project()
      req(srvy, rschr, proj)
      survey_studies_data(survey = srvy, researcher = rschr, project = proj)
    })

    applicable_events = reactive({
      study = current_study()
      project = current_project()
      researcher = current_researcher()
      survey = current_survey()
      req(study, project, researcher, survey)
      survey_events_data(survey, study, researcher, project)
    })

    study_situations = reactive({
      project = current_project()
      researcher = current_researcher()
      survey = current_survey()
      req(project, researcher, survey)
      studied_situations(survey, researcher, project)
    })

    study_events = reactive({
      project = current_project()
      researcher = current_researcher()
      survey = current_survey()
      req(project, researcher, survey)
      studied_events(survey, researcher, project)
    })

    study_aspects = reactive({
      project = current_project()
      researcher = current_researcher()
      survey = current_survey()
      req(project, researcher, survey)
      studied_aspects(survey, researcher, project)
    })

    survey_events = reactive({
      project = current_project()
      researcher = current_researcher()
      survey = current_survey()
      req(project, researcher, survey)
      realizable_events(survey, researcher, project)
    })

    applicable_situations = reactive({
      study = current_study()
      situation = study_situations()
      priority = study_priority()
      revent = survey_events()
      event = study_events()
      aspect = study_aspects()
      project = current_project()
      researcher = current_researcher()
      survey = current_survey()
      req(study, project, researcher, survey)
      survey_situations_data(survey, study, researcher, project,
                             ignored_events = input$events_ignored,
                             ignored_types = input$types_ignored,
                             ignored_aspects = input$aspects_ignored,
                             study_situations = situation,
                             study_events = event,
                             study_priority = priority,
                             study_aspects = aspect,
                             survey_events = revent)
    })

    applicable_aspects = reactive({
      study = current_study()
      project = current_project()
      researcher = current_researcher()
      survey = current_survey()
      req(study, project, researcher, survey)
      survey_aspects_data(survey, study, researcher, project)
    })

    # TODO: Redundant - see study_subjects
    study_subject = reactive({
      survey = current_survey()
      researcher = current_researcher()
      project = current_project()
      req(survey, researcher, project)
      studied_subjects(survey, researcher, project)
    })

    applicable_types = reactive({
      study = current_study()
      project = current_project()
      researcher = current_researcher()
      survey = current_survey()
      priority = study_priority()
      subject = study_subject()
      req(study, project, researcher, survey)
      survey_types_data(survey, study, researcher, project,
                        study_priority = priority,
                        study_subject = subject)
    })

    all_survey_questions = reactive({
      survey = current_survey()
      researcher = current_researcher()
      project = current_project()
      req(project, researcher, survey)
      survey_questions(survey, researcher, project)
    })

    applicable_survey_questions = reactive({
      survey = current_survey()
      study = current_study()
      researcher = current_researcher()
      project = current_project()
      question = all_survey_questions()
      situation = study_situations()
      aspect = study_aspects()
      event = study_events()
      req(study, project, researcher, survey)
      survey_questions_applicable(survey, study, researcher, project,
                                  all_questions = question,
                                  all_situations = situation,
                                  all_aspects = aspect,
                                  all_events = event,
                                  ignored_aspects = input$aspects_ignored,
                                  ignored_situations = input$situations_ignored,
                                  ignored_events = input$events_ignored,
                                  ignored_types = input$types_ignored)
    })

    study_priority = reactive({
      project = current_project()
      researcher = current_researcher()
      survey = current_survey()
      req(project, researcher, survey)
      study_priorities(survey, researcher, project)
    })

    applicable_questions = reactive({
      study = current_study()
      project = current_project()
      researcher = current_researcher()
      survey = current_survey()
      priority = study_priority()
      question = applicable_survey_questions()
      req(study, project, researcher, survey)
      survey_questions_data(survey, study, researcher, project,
                            ignored_aspects = input$aspects_ignored,
                            ignored_types   = input$types_ignored,
                            ignored_situations = input$situations_ignored,
                            ignored_events = input$events_ignored,
                            applicable_questions = question,
                            study_priority = priority)
    })

    subject_aspects = reactive({
      survey = current_survey()
      researcher = current_researcher()
      project = current_project()
      req(project, researcher, survey)
      interesting_aspects(survey, researcher, project)
    })

    survey_types = reactive({
      survey = current_survey()
      researcher = current_researcher()
      project = current_project()
      subject_types(survey, researcher, project)
    })

    study_subjects = reactive({
      survey = current_survey()
      researcher = current_researcher()
      project = current_project()
      req(project, researcher, survey)
      studied_subjects(survey, researcher, project)
    })

    study_events = reactive({
      survey = current_survey()
      researcher = current_researcher()
      project = current_project()
      req(survey, researcher, project)
      studied_events(survey, researcher, project)
    })

    study_situations = reactive({
      survey = current_survey()
      researcher = current_researcher()
      project = current_project()
      req(survey, researcher, project)
      studied_situations(survey, researcher, project)
    })

    dropbox = reactive({
      as.integer(Sys.time())
    })

    study_aspects = reactive({
      survey = current_survey()
      researcher = current_researcher()
      project = current_project()
      req(survey, researcher, project)
      studied_aspects(survey, researcher, project)
    })

    question_deck = reactive({
      s = current_study()
      questions = all_survey_questions()
      aspects   = subject_aspects()
      events    = survey_events()
      req(s)
      questions %>%
        filter(! aspect %in% input$ignored_aspects) %>%
        inner_join(aspects, by = "aspect") %>%
        inner_join(events, by = "aspect") %>%
        inner_join(study_subjects(), by = "type") %>%
        filter(study == s) %>%
        inner_join(study_aspects(), by = c("study", "aspect")) %>%
        inner_join(study_events(), by = c("study", "event")) %>%
        inner_join(study_situations(), by = c("study", "type")) %>%
        filter(! type %in% input$types_ignored,
               ! situation %in% input$situations_ignored,
               ! event %in% input$events_ignored) %>%
        identity()
    })

    applicable_subjects = reactive({
      deck = question_deck()
      req(deck)
      unique(deck$subject)
    })

    survey_question = reactive({
      survey = current_survey()
      researcher = current_researcher()
      project = current_project()
      req(survey, researcher, project)
      survey_questions(survey, researcher, project)
    })

    # NOT TO BE CONFUSED WITH THE QUESTIONS DECK!!!
    questions_stack = reactive({
      survey = current_survey()
      study  = current_study()
      researcher = current_researcher()
      project = current_project()
      old = old_answers() # This will invalidate every time.

      req(survey, study, researcher, project, old)

      #
      if(!isTruthy(input$filter_already_answered)) {
        old <- NULL
      }

      # These needed to be processed kind of funny to return the right values
      priority_aspect = input$aspects_prioritized
      priority_event  = input$events_prioritized
      priority_type = input$types_prioritized
      priority_situation = input$situations_prioritized
      ignored_aspect = input$aspects_ignored
      ignored_event = input$events_ignored
      ignored_type = input$types_ignored
      ignored_situation = input$situations_ignored

      s = applicable_subjects()
      ignored_subject = s[! s %in% input$census]
      Q = unlist(applicable_questions())
      # TODO: Some kind of bug doesn't properly filter out ignored questions.
      ignored_question = Q[! Q %in% input$questions_shown]
      current_order = input$arrangement
      question = survey_question()
      subject_aspect = subject_aspects()
      survey_event = survey_events()
      study_subject = study_subjects()
      study_event = study_events()
      study_situation = study_situations()
      study_aspect = study_aspects()
      priority = study_priority()
      req(study_priority, study_aspect, study_situation, subject_aspect, study_event)
      stack =
        survey_questions_stack(survey = survey, study = study,
                               researcher = researcher, project = project,
                               prioritized_aspects = priority_aspect,
                               prioritized_events = priority_event,
                               prioritized_types = priority_type,
                               prioritized_situations = priority_situation,
                               ignored_aspects = ignored_aspect,
                               ignored_events = ignored_event,
                               ignored_types = ignored_type,
                               ignored_situations = ignored_situation,
                               ignored_subjects = ignored_subject,
                               ignored_questions = ignored_question,
                               arrangement_order = current_order,
                               survey_question = question,
                               subject_aspect = subject_aspect,
                               survey_event = survey_event,
                               study_subject = study_subject,
                               study_event = study_event,
                               study_situation = study_situation,
                               study_aspect = study_aspect,
                               study_priority = priority,
                               apply_priority = applied_priority(survey, study, researcher, project, priority),
                               already_answered = old)
    })

    output$num_questions = renderText({
      paste(nrow(questions_stack()), "questions")
    })

    output$questions_stack_table = renderTable(questions_stack())

    output$survey = renderUI({
      list(selectInput("survey", label = toupper("Survey"),
                       choices = available_surveys(), selected = 1) %>%
             helper(content = "survey"))
    })

    output$project = renderUI({
      p = available_projects()
      list(selectInput("project", label = toupper("Project"),
                       choices = setNames(p, toupper(p)),
                       selected = 1) %>%
             helper(content = "project"))
    })


    output$recommended_priorities = renderUI({
      list(h4(),
           checkboxInput("use_recommended_priorities", "Use recommended priorities", value = TRUE) %>%
             helper(content = "recommended_priorities"))
    })

    observeEvent(input$use_recommended_priorities, {
      if(isTruthy(input$use_recommended_priorities)) {
        # TODO:
        #
        # Reset arrangements and every other customization of the prioritization.
        warning("Priorities may have been changed. They should be reset automatically.")
      }
    })

    appropriate_prioritization_options = reactive({
      if(isTruthy(input$use_recommended_priorities)) {
        c("Remaining", "Question", "Subject")
      } else {
        c("Remaining", "Arrangement", "Question", "Subject", "Situation", "Aspect", "Observation", "Type")
      }
    })

    output$prioritizing = renderUI({
      pchoices = appropriate_prioritization_options()
      list(h4(),
           selectInput("prioritizing",
                       label = "PRIORITIZE BY",
                       choices = toupper(pchoices)) %>%
             helper(content = "priority_chooser"))
    })

    output$remaining_priorities = renderUI({
      list(h4(),
           conditionalPanel(
             condition = "input.prioritizing == 'REMAINING'",
             list(checkboxInput("filter_already_answered", "Filter questions already answered by others", value = TRUE) %>%
                    helper(content = "already_answered"),
                  checkboxInput("filter_confirmed_only", "Filter only on researcher confirmed answers", value = TRUE) %>%
                    helper(content = "confirmed_only"),
                  actionButton("refresh_answers", "Refresh Answers"))
           )
      )
    })

    poll_already_submitted_answers = reactive({
      project = current_project()
      researcher = current_researcher()
      survey = current_survey()
      req(project, researcher, survey, input$filter_confirmed_only)
      poll = survey_answer_submissions(survey, researcher, project, confirmed_only = input$filter_confirmed_only)
      if(isTruthy(input$confirmed_only)) {
        old_answers(distinct(bind_rows(new_answers(), poll)))
      } else {
        old_answers(distinct(bind_rows(old_answers(), poll)))
      }
    })

    refresh_already_answered = reactive({
      req(input$filter_already_answered)
      if(input$filter_already_answered) {
        poll_already_submitted_answers()
      }
    })

    observeEvent(input$filter_already_answered, {
      refresh_already_answered()
    })

    observeEvent(input$refresh_answers, {
      refresh_already_answered()
    })

    observeEvent(input$filter_confirmed_only, {
      refresh_already_answered()
    })

    output$lucky_priorities = renderUI({
      list(h4(),
           conditionalPanel(
             condition = "input.prioritizing == 'FEELING LUCKY'",
             numericInput("num_random_questions", label = "How many questions to answer?",
                          value = 10, min = 1, max = 1000, step = 1)
           )
      )
    })

    output$event_priorities = renderUI({
      list(h4(),
        conditionalPanel(
          condition = "input.prioritizing == 'OBSERVATION'",
          bucket_list(
            header = "",
            group_name = "event_list_group",
            add_rank_list(
              text = "Prioritizing first",
              labels = applicable_events(),
              input_id = "events_prioritized"
            ),
            add_rank_list(
              text = "Ignoring for now",
              labels = NULL,
              input_id = "events_ignored"
            )
          ) %>%
            helper(content = "event_priority")
        ))
    })

    output$arrangement_priorities = renderUI({
      list(h4(),
           conditionalPanel(
        condition = "input.prioritizing == 'ARRANGEMENT'",
        rank_list(
          text = "",
          labels = default_question_deck_arrangement_data(),
          input_id = "arrangement"
        ) %>%
          helper(content = "arrangement")
      ))
    })

    output$situation_priorities = renderUI({
      list(h4(),
        conditionalPanel(
          condition = "input.prioritizing == 'SITUATION'",
          bucket_list(
            header = "",
            group_name = "situation_bucket_list",
            add_rank_list(
              text = "Prioritizing first",
              labels = applicable_situations(),
              input_id = "situations_prioritized"
            ),
            add_rank_list(
              text = "Ignoring for now",
              labels = NULL,
              input_id = "situations_ignored"
            )
          ) %>%
            helper(content = "situation_priority")
      ))
    })

    output$aspect_priorities = renderUI({
      list(h4(),
        conditionalPanel(
        condition = "input.prioritizing == 'ASPECT'",
        bucket_list(
          header = "",
          group_name = "aspect_bucket_list",
          add_rank_list(
            text = "Prioritizing first",
            labels = applicable_aspects(),
            input_id = "aspects_prioritized"
          ),
          add_rank_list(
            text = "Ignoring for now",
            labels = NULL,
            input_id = "aspects_ignored"
          )
        ) %>%
          helper(content = "aspect_priority")
      ))
    })

    output$question_priorities = renderUI({
      conditionalPanel(
        condition = "input.prioritizing == 'QUESTION'",
        list(
          h4(),
          pickerInput("questions_shown",
                      label    = toupper("Questions"),
                      choices = applicable_questions(),
                      selected = unlist(applicable_questions()),
                      multiple = TRUE,
                      options = list(
                        `actions-box` = TRUE,
                        size = 10,
                        `selected-text-format` = "count > 3")) %>%
            helper(content = "question_priority"))
      )
    })

    output$type_priorities = renderUI({
      list(h4(),
           conditionalPanel(
        condition = "input.prioritizing == 'TYPE'",
        bucket_list(
          header = "",
          group_name = "type_bucket_list",
          add_rank_list(
            text = "Prioritizing first",
            labels = applicable_types(),
            input_id = "types_prioritized"

          ),
          add_rank_list(
            text = "Ignoring for now",
            labels = NULL,
            input_id = "types_ignored"
          )
        ) %>%
          helper(content = "type_priority")
      ))
    })

    output$subject_priorities = renderUI({
      list(h4(),
           conditionalPanel(
        condition = "input.prioritizing == 'SUBJECT'",
        list(
          h4(),
          multiInput("census",
                     label = toupper("Subjects"),
                     selected = applicable_subjects(),
                     choices = applicable_subjects()) %>%
            helper(content = "subject_priority"),
          actionButton("invert_census", "Invert"),
          actionButton("clear_census", "Clear"))
      ))
    })

    output$studies = renderUI({
      list(selectInput("study", label = toupper("Study"),
                       choices = available_studies(),
                       selected = 1) %>%
             helper(content = "study"))
    })

    output$researcher = renderUI({
      list(selectInput("researcher", label = toupper("Researcher"),
                       choices = available_researchers(),
                       selected = 1) %>%
             helper(content = "researcher"))
    })

    output$questions_test = renderPrint({
      applicable_questions()
    })

    output$aspects_ignored_test = renderPrint({
      input$aspects_ignored
    })

    output$aspects_ignored_test = renderPrint({
      input$events_ignored
    })

    observeEvent(input$invert_census, {
      s = applicable_subjects()
      updateMultiInput(session, inputId = "census",
                       selected = s[!s %in% input$census])
    })

    observeEvent(input$clear_census, {
      updateMultiInput(session, inputId = "census", selected = "")
    })

    default_answers =
      tibble(question = character(),
             subject  = character(),
             aspect   = character(),
             event    = character(),
             situation = character(),
             type     = character(),
             study    = character())

    old_answers = reactiveVal(default_answers) # all answers to filter on
    new_answers = reactiveVal(default_answers) # new answers to filter on

    current_question = reactiveVal(1L)

    current_question_record = reactive({
      stack = questions_stack()
      Q = current_question()
      req(stack, Q)
      stack %>%
        slice(Q)
    })

    output$current_question_table = renderTable({
      current_question_record()
    })

    selected_questions = reactive({
      input$choices
    })

    selected_subjects = reactive({
      subj = applicable_subjects()
      subj[subj %in% input$census]
    })

    stack_size = reactive({
      stack = questions_stack()
      req(stack)
      nrow(stack)
    })

    reconcile_question = reactive({
      Q = current_question()
      N = stack_size()
      if(Q > N) {
        current_question(1L)
      }
    })

    next_question = reactive({
      Q = current_question()
      N = stack_size()
      req(Q, N)
      if(Q < N) {
        current_question(Q + 1L)
        message("Incrementing question")
      } else {
        current_question(1L)
        message("Proceding to first question")
      }
      Q1 = current_question()
      message("Current Question updated from: ", Q, " to: ", Q1, " with stack size: ", N)
    })

    prev_question = reactive({
      Q = current_question()
      N = stack_size()
      req(Q, N)
      if(Q > 1L) {
        current_question(Q - 1L)
      } else {
        current_question(N)
      }
    })

    observeEvent(input$skip, {
      if(input$feedback_requested %% 2 == 1) {
        updateTextAreaInput(inputId = "feedback", value = "")
        click("feedback_requested")
      }
      next_question()
    })

    # TODO: This is triggering a change to the questions_stack.
    observeEvent(input$submit, {
      message("Beginning submission!")
      survey = current_survey()
      drop_box = dropbox()
      record = isolate(current_question_record())
      respondent = current_respondent()
      researcher = current_researcher()
      project = current_project()
      message("Isolating responses!")
      parts = isolate(form_parts())
      ans = lapply(parts, function(part) {
               a = as.character(input[[paste0("part__", part)]])
               setNames(a, rep(part, length(a)))
      })
      message("Checking for feedback!")
      has_feedback = input$feedback_requested %% 2 == 1

      if(has_feedback) {
        ans <- c(ans, list(feedback = input$feedback))
      }
      message("Preparing answers!")
      ans <- unlist(ans, use.names = TRUE)
      ans <- ans[ans != ""]
      ans2 = as.character(ans)
      names(ans2) <- names(ans)
      message("Making the submission!")
      submit =
        submit_answer(survey = survey,
                    drop_box = drop_box,
                    record = record,
                    respondent = respondent,
                    answer = ans2,
                    researcher = researcher,
                    project = project,
                    return_submission = TRUE)

      message("Caching submissions for this session!")
      # Keep knowledge of submission available in the session in case the respondent
      # wants to temporarily filter out already submitted questions.
      old_answers(bind_rows(old_answers(), submit))
      new_answers(bind_rows(new_answers(), submit))

      message("Dealing with feeback and proceeding to next question.")
      if(has_feedback) {
        updateTextAreaInput(inputId = "feedback", value = "")
        click("feedback_requested")
      }

      next_question()
      message("Done with submission process!")
    })

    observeEvent(input$prev, {
      if(input$feedback_requested %% 2 == 1) {
        updateTextAreaInput(inputId = "feedback", value = "")
        click("feedback_requested")
        message("Prev: ", input$feedback_requested %% 2)
      }
      prev_question()
    })

    current_question = reactiveVal(1L)
    # TODO: This event doesn't seem like a good idea to me when considered
    #       with the functionality of parts remaining.
    observeEvent(questions_stack(), {
      message("Questions Stack change triggered!")
      reconcile_question()
      message("Stack: ", input$feedback_requested %% 2)
    })

    current_respondent = reactive({
      respondent = session$user
      if(is.null(respondent)) {
        user()
      } else {
        str_extract(tolower(respondent), "[a-z0-9]+")
      }
    })

    subject_framing = reactive({
      survey = current_survey()
      researcher = current_researcher()
      project = current_project()
      subject_framings(survey, researcher, project)
    })

    question_framing = reactive({
      survey = current_survey()
      researcher = current_researcher()
      project = current_project()
      req(survey, researcher, project)
      framing = subject_framing()
      record = current_question_record()
      rtype = record$type
      req(record, survey, researcher, project, rtype, framing)
      subject_framings_data(survey = survey,
                            type = rtype,
                            researcher = researcher,
                            project = project,
                            subject_framing = framing)
    })

    output$posed_question = renderUI({
      record = current_question_record()
      req(record)
      framing = question_framing()
      list(h3(HTML(record %>% glue::glue_data(framing))) %>%
             helper(content = "framing"),
           h3(),
           h2(record$phrasing) %>%
             helper(content = "phrasing"))
    })

    current_form = reactive({
      stack = current_question_record()
      stack$form
    })

    survey_forms = reactive({
      survey = current_survey()
      researcher = current_researcher()
      project = current_project()
      req(survey, researcher, project)
      survey_answer_forms(survey, researcher, project)
    })

    form_parts = reactive({
      fm = current_form()
      forms = survey_forms()
      req(forms)
      forms %>%
        filter(form == fm) %>%
        pull(part) %>%
        unique()
    })

    output$answer   = renderUI({
      stack = questions_stack()
      if(nrow(stack) == 0) {
        return("")
      }

      form = current_form()
      forms = survey_forms()
      parts = form_parts()
      lapply(parts, function(part) build_interface(form, part, forms))
    })
  }
}

#' Make a tidyq2 survey app.
#'
#' Apps should be deployable against arbitrary templates. The survey researcher
#' should be in complete control of the templates without interference from anyone
#' else.
#'
#' @return Shiny App.
#' @importFrom shiny shinyApp
#' @export
tidyq2_survey_app = function(blessed_projects = "demo") {
  ui = tidyq2_interface()
  srv = tidyq2_server(blessed_projects)
  shinyApp(ui, srv)
}
