

#' Helper function to query the shiny survey tables.
#' @param path Character(1).
#' @param project Character(1).
#' @param survey Character(1).
#' @param researcher Character(1).
#' @importFrom dplyr select
#' @importFrom magrittr %>%
#' @importFrom tidyfs explore project_users set_tidy_project
#' @return Data Frame.
#' @export
survey_table_query = function(path, project, survey, researcher, return_template = FALSE) {
  old = set_tidy_project(project)
  on.exit(set_tidy_project(old))
  stopifnot(length(researcher) == 1,
            researcher %in% project_users(project),
            length(path) == 1,
            length(survey) == 1)

  result =
    explore(path = file.path("shiny/survey", survey, path),
            default_owner = researcher, owner = researcher,
            drop_after = "survey", template = return_template)

  result %>%
    select(-one_of("owner")) %>%
    suppressWarnings()
}

#' Defined questions list and how they are displayed.
#' @param survey Character(1) name of survey.
#' @param researcher Character(1) name of researcher who owns the survey.
#' @param project Character(1) tidy project.
#' @importFrom tidyfs tidy_project
#' @export
survey_questions = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query("questions", project, survey, researcher)
}

#' Show only the survey questions applicable to given study within survey.
#' @inheritParams survey_questions
#' @param study Character(1) study name.
#' @param ignored_aspects Character aspects to ignore.
#' @param ignored_situations Character situations to ignore.
#' @param ignored_events Character events to ignore.
#' @param ignored_types Character types to ignore.
#' @return Data Frame of all applicable questions in the current context.
#' @export
survey_questions_applicable = function(survey, study,
                                       researcher = tidy_researcher(),
                                       project = tidy_project(),
                                       all_questions  = survey_questions(survey, researcher, project),
                                       all_situations = studied_situations(survey, researcher, project),
                                       all_events = studied_events(survey, researcher, project),
                                       all_aspects = studied_aspects(survey, researcher, project),
                                       ignored_aspects = character(),
                                       ignored_situations = character(),
                                       ignored_events = character(),
                                       ignored_types = character()) {
  # TODO:
  # How could this have ever worked?
  questions = all_questions
  s = study
  aspects = all_aspects %>% filter(study == s)
  types = all_situations %>% filter(study == s)
  events = all_events %>% filter(study == s)

  questions %>%
    inner_join(aspects, by = "aspect") %>%
    inner_join(types, by = "study") %>%
    inner_join(events, by = "study") %>%
    filter(! aspect %in% ignored_aspects,
           ! situation %in% ignored_situations,
           ! event %in% ignored_events,
           ! type %in% ignored_types) %>%
    select(names(questions)) %>%
    distinct()
}

#' Defined questions list and how they are displayed.
#' @param survey Character(1) name of survey.
#' @param researcher Character(1) name of researcher who owns the survey.
#' @param project Character(1) tidy project.
#' @importFrom tidyfs tidy_project
#' @export
survey_studies = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query("studies", project, survey, researcher)
}

#' Defined aspects used for all studies within a survey.
#' @param survey Character(1) name of survey.
#' @param researcher Character(1) name of researcher who owns the survey.
#' @param project Character(1) tidy project.
#' @importFrom tidyfs tidy_project
#' @export
survey_aspects = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query("aspects", project, survey, researcher)
}


#' See actually studied subjects in surveys.
#'
#' @inheritParams survey_questions
#' @return Data Frame
#' @export
studied_subjects = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query("studied/subjects", project, survey, researcher)
}

#' See actually studied situations in surveys.
#' @inheritParams survey_questions
#' @return Data Frame
#' @export
studied_situations = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query("studied/situations", project, survey, researcher)
}

#' See actually studied aspects in surveys.
#' @inheritParams survey_questions
#' @return Data Frame
#' @export
studied_aspects = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query("studied/aspects", project, survey, researcher)
}

#' Pull out the gluable templates for framing questions in terms of types of subjects.
#' @inheritParams survey_questions
#' @return Data Frame
#' @export
subject_framings = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query("subject/framings", project, survey, researcher)
}

#' See lexical overview of research priorities.
#'
#' Complex research problems can only be approached efficiently when they can be
#' intelligently prioritized.
#'
#' This prioritization must be inherently lexical: meaning that there is an established
#' order of prioritization and this order of prioritization must usually be defined at
#' multiple levels of complexity.
#'
#' TODO:
#'
#' The first column should be renamed 'research' from 'study'. 'research'
#' can refer to a study, or the survey itself, or the subjects. So, it fits
#' pretty well.
#' @inheritParams survey_questions
#' @return Data Frame
#' @export
study_priorities = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query("studied/priorities", project, survey, researcher)
}


#' Ensure that the studies referenced in the survey are consistent among the
#' associated tables.
#'
#' @inheritParams survey_questions
#' @return Logical(1) whether or not the study names are consistent across the different tables.
#' @export
study_consistency_check = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  priority   = study_priorities(survey, researcher, project) %>%
    filter(category == "study") %>%
    select(-study, -category) %>%
    rename(study = domain)
  studies    = survey_studies(survey, researcher, project)
  events     = studied_events(survey, researcher, project)
  situations = studied_situations(survey, researcher, project)
  aspects    = studied_aspects(survey, researcher, project)
  all(c(events %>% pull(study),
        situations %>% pull(study),
        aspects %>% pull(study),
        priority %>% pull(study)) %in% studies$study)
}

#' Ensure that the events referenced in the survey are consistent among the
#' associated tables.
#'
#' @inheritParams survey_questions
#' @importFrom dplyr select distinct pull
#' @return Logical(1) whether or not the event names are consistent across the different tables.
#' @export
event_consistency_check = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  priority = study_priorities(survey, researcher, project) %>%
    filter(category == "event") %>%
    select(-category) %>%
    rename(event = domain)
  revents = realizable_events(survey, researcher, project) %>%
    select(event) %>%
    distinct()
  sevents    = studied_events(survey, researcher, project) %>%
    select(event) %>%
    distinct()
  all(c(sevents %>% pull(event), priority %>% pull(event)) %in% studies$event)
}

#' Ensure that the aspects referenced in the survey are consistent among the associated tables.
#'
#' @inheritParams survey_questions
#' @return Logical(1) whether or not the event names are consistent across the different tables.
#' @export
aspect_consistency_check = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  priority = study_priorities(survey, researcher, project) %>%
    filter(category == "aspect") %>%
    select(-category) %>%
    rename(aspect = domain)
  aspects    = interesting_aspects(survey, researcher, project)
  studied    = studied_aspects(survey, researcher, project)
  all(c(studied %>% pull(aspect), priority %>% pull(aspect)) %in% aspects$aspect)
}

#' Ensure that the situations referenced in the survey are consistent among the associated tables.
#'
#' @inheritParams survey_questions
#' @return Logical(1) whether or not the situation names are consistent across the different tables.
#' @export
situation_consistency_check = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  priority = study_priorities(survey, researcher, project) %>%
    filter(category == "situation") %>%
    select(-category) %>%
    rename(situation = domain)
  studied = studied_situations(survey, researcher, project)
  all(c(priority %>% pull(situation)) %in% studied$situation)
}

#' Ensure that the types referenced in the survey are consistent among the associated tables.
#'
#' @inheritParams survey_questions
#' @return Logical(1) whether or not the event names are consistent across the different tables.
#' @export
type_consistency_check = function(survey, researcher = tidy_researcher(), project = tidy_project(),
                                  study_priority = study_priorities(survey, researcher, project),
                                  survey_types = subject_types(survey, researcher, project),
                                  study_subjects = studied_subjects(survey, researcher, project)) {
  priority = study_priority %>%
    filter(category == "type") %>%
    select(-category) %>%
    rename(type = domain)
  types =  survey_types
  subjects = study_subjects
  all(c(subjects %>% pull(type), priority %>% pull(type)) %in% types$type)
}


#' See actually studied events in surveys.
#'
#' @inheritParams survey_questions
#' @return Data Frame
#' @importFrom dplyr select
#' @importFrom magrittr %>%
#' @importFrom tidyfs explore
#' @export
studied_events = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query("studied/events", project, survey, researcher)
}

#' See actually studied events in surveys.
#'
#' @inheritParams survey_questions
#' @return Data Frame.
#' @importFrom tidyfs tidy_project
#' @export
realizable_events = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query("subject/events", project, survey, researcher)
}

#' See actually studied subject types in surveys.
#'
#' @inheritParams survey_questions
#' @return Data Frame.
#' @importFrom tidyfs tidy_project
#' @export
subject_types = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query("subject/types", project, survey, researcher)
}

#' Survey event data for the tidyq2 shiny app.
#' @param study Character study name.
#' @inheritParams survey_questions
#' @importFrom dplyr distinct
#' @return Character.
survey_events_data = function(survey, study, researcher = tidy_researcher(), project = tidy_project(),
                              survey_events = realizable_events(survey, researcher, project),
                              study_events = studied_events(survey, researcher, project),
                              study_priority = study_priorities(survey, researcher, project)) {
  if(is.null(study)) {
    events = survey_events %>%
      select(event, aspect) %>%
      distinct()
    p = pull_unique(events, "event")
    setNames(standard_rename(p), p)
  } else {
    s_events = study_events
    s = study
    s_events <- filter(s_events, study %in% s)
    priority = study_priority
    priority <- filter(priority, study %in% s, category == "event")
    if(nrow(priority) == 0) {
      p = pull_unique(s_events, "event")
      setNames(standard_rename(p), p)
    } else {
      priority = select(priority, study, event = domain, priority)
      p = pull_prioritized(s_events, priority, "event")
      setNames(standard_rename(p), p)
    }
  }
}

#' Return data needed by the app to frame the question for the given type of subject.
#' @param survey Character(1) survey name.
#' @param type Character(1) subject type.
#' @param researcher Character(1) researcher user id.
#' @param project Character(1).
#' @param subject_framing Data Frame taken from \code{subject_framings} by default.
#' @param default_framing Character(1) default to use if nothing is entered.
#' @return Character(1) framing which is passed to the phrasing argument of \code{\link{in_context}}.
#' @importFrom magrittr %>%
#' @importFrom dplyr filter first pull
subject_framings_data = function(survey, type, researcher = tidy_researcher(), project = tidy_project(),
                                 subject_framing = subject_framings(survey, researcher, project),
                                 default_framing = "How would {subject} respond by {event} when {situation}:") {
  stopifnot(is.data.frame(subject_framing))
  # m = missing(subject_framing)
  # n = is.null(subject_framing)
  # r = nrow(subject_framing) == 0
  # y = missing(type)
  # p = is.null(type)
  # s = nchar(type) == 0
  # message(which(c(m, n, r, y, p, s)))

  if(is.null(subject_framing) || nrow(subject_framing) == 0 || is.null(type) || nchar(type) == 0) {
    return(default_framing)
  }
  x = type
  framing =
    subject_framing %>%
    filter(type == x) %>%
    pull(framing) %>%
    first()

  has_subject = grepl(pattern = "{subject}", x = framing, fixed = TRUE)
  if(length(framing) == 0 || (!has_subject)) {
    framing <- default_framing
  }
  framing
}

#' A default alphabetical ordering scheme for prioritizing the default order in which
#' questions are shown to the respondent.
#'
#' This function was useful for development. However, this really isn't a priority. A
#' priority is a number. All this function does is provide a factor ordering.
#' @param data Data Frame which holds the non-prioritized questions.
#' @param x Character(1) context to organize by.
#' @return Character.
alphabetical_priority = function(data, x) {
  stopifnot(all(!is.na(x)), is.data.frame(data))
  sort(unique(data[[x]]))
}

#' Applies priorities to levels of categorical variables using the priorities table.
#'
#' This is a higher order function designed to sort a questions deck one variable at a time.
#'
#' We need to have some conventions to define how priorities work.
#'
#' Researchers can define priorities for particular studies. In fact, they might have very different
#' priorities for different studies. However, sometimes researchers are a little sloppy in that they
#' might forget to apply a priority to a particular domain within a category. In that case, this function
#' defaults to using alphabetical order for the category so that they can clearly see that something looks
#' strange. The corresponding numerical scores are defined such that these forgotten domains are assigned
#' a priority of at most half the minimum of the specified domains where this value is what is given for
#' the first element in sorted order. The second element is then assigned 1/3 of the priority, and the
#' third 1/4 the priority, etc.
#'
#' This function focuses on dealing with marginal priorities one variable at a time. Right now it seems
#' easiest to manage the full ordering of the questions deck through also choosing an ordering for
#' arranging these categories. However, there may be better ways in some situations. On potential
#' application for these priorities is to randomly sample some set of N submission for the respondent
#' to fill out so that they aren't overwhelmed with an apparently unending task.
#'
#' The only other case we really have to deal with up front is how to take alternative priorities from
#' the respondent. It might be nice if these priorities just needed to be higher than the other priorities
#' since the respondent cannot enter quantitative priorities. They might as well be one larger than the
#' ceiling of the maximum priority level. However, it's not clear to me that this is the case. When the
#' respondent prioritizes things, they have to want to completely replace the default priorities. They
#' only change priorities via sorting and with that sorting they have to specify everything for the things
#' they can actually priortize.
#'
#' @inheritParams survey_questions
#' @param study Character(1) or NULL.
#' @param study_priority Data Frame like that produced by \code{\link{study_priorities}}.
#' @param category Character(1) can either be 'study', 'question', 'subject', 'type', 'aspect', 'event', or 'situation'.
#' @param x Character realized levels of one of the valid categories.
#' @return Ordered Factor vector.
#' @export
applied_priority = function(survey, study, researcher = tidy_researcher(), project = tidy_project(),
                          study_priority = study_priorities(survey, researcher, project)) {
  s = study
  priority = study_priority %>%
    filter(study %in% s)

  function(x, category) {
    stopifnot(length(category) == 1,
              category %in% get("valid_categories", envir = tidyq2_globals))
    ctg = category
    priority <- priority %>%
      filter(category == ctg)
    domain = as.character(priority$domain)
    xdomain = sort(setdiff(unique(x), domain))
    scores = as.numeric(priority$priority)
    if(length(scores) > 0) {
      stopifnot("Priorities should not be missing."  = all(!is.na(scores)),
                "Priorities should be finite."       = is.finite(scores),
                "Priorities should be all positive." = all(scores >= 0))
      min_score = min(scores, na.rm = TRUE)
    } else {
      min_score = 1
    }
    xscores = min_score/(2 + seq_along(xdomain) - 1)
    full_domain = c(domain, xdomain)
    full_scores = c(scores, xscores)
    y = reorder(full_domain, full_scores)
    x <- factor(x, levels = levels(y), ordered = TRUE)
    attr(x, "scores") <- setNames(full_scores, full_domain)
    attr(x, "scores") <- sort(attr(x, "scores"))
    x
  }
}

#' Default way in which questions are lexically priorities.
#' @return Named Character vector.
default_question_deck_arrangement_data = function() {
  x = get("default_arrangement", envir = tidyq2_globals)
  y = names(x)
  names(y) <- x
  y
}

#' The questions deck served to respondents.
#'
#' The goal for this deck is that it can be pre-ordered by the survey researcher but also
#' reordered and filtered by the survey respondent.
#'
#' The pre-ordering of the questions deck by the researcher is achieved through processing
#' the \code{\link{study_priorities}} function which returns the corresponding data frame.
#' The priorities in that data frame are passed to \code{\link[stats]{reorder}}. If no
#' priorities are given, then alphabetical priorities are applied.
#'
#' @inheritParams survey_questions
#' @param study Character(1) study name.
#' @param prioritized_aspects Character or NULL names of aspects in order of priority.
#' @param prioritized_events Character or NULL names of events in order of priority.
#' @param prioritized_types Character or NULL names of types in order of priority.
#' @param prioritized_situations Character or NULL names of situations in order of priority.
#' @param ignored_aspects Character aspect names for which related questions should be excluded.
#' @param ignored_events Character event names for which related questions should be excluded.
#' @param ignored_types Character type names for which related questions should be excluded.
#' @param ignored_situations Character situation names for which related questions should be excluded.
#' @param ignored_subjects Character subject names which should be excluded.
#' @param ignored_questions Character question names which should be excluded anyway even if not otherwise.
#' @param arrangement_order Character(4) which must contain an ordering for calling the dplyr arrange function.
#' @param survey_question Data Frame like \code{\link{survey_questions}} used for shiny caching.
#' @param subject_aspect Data Frame like \code{\link{interesting_aspects}} used for shiny caching.
#' @param survey_event Data Frame like \code{\link{realizable_events}} used for shiny caching.
#' @param study_subject Data Frame like \code{\link{studied_subjects}} used for shiny caching.
#' @param study_situation Data Frame like \code{\link{studied_situations}} used for shiny caching.
#' @param study_aspect Data Frame like \code{\link{studied_aspects}} used for shiny caching.
#' @param study_priority Data Frame like \code{\link{study_priorities}} used for reordering.
#' @param apply_priority Data Frame lik \code{\link{applied_priorities}} used for reordering.
#'   available.
#' @return Data Frame of questions to ask of subjects.
#' @importFrom dplyr select inner_join filter row_number across arrange desc anti_join
#' @importFrom magrittr %>%
#' @export
survey_questions_stack = function(survey, study, researcher = tidy_researcher(), project = tidy_project(),
                                 prioritized_aspects = NULL, prioritized_events = NULL,
                                 prioritized_types = NULL, prioritized_situations = NULL,
                                 # Other prioritizations must come from the prioritizations table for now
                                 ignored_aspects = character(), ignored_events = character(),
                                 ignored_types = character(), ignored_situations = character(),
                                 ignored_subjects = character(), ignored_questions = character(),
                                 arrangement_order = get("default_arrangement", envir = tidyq2_globals),
                                 survey_question = survey_questions(survey, researcher, project),
                                 subject_aspect = interesting_aspects(survey, researcher, project),
                                 survey_event = realizable_events(survey, researcher, project),
                                 study_subject = studied_subjects(survey, researcher, project),
                                 study_event = studied_events(survey, researcher, project),
                                 study_situation = studied_situations(survey, researcher, project),
                                 study_aspect = studied_aspects(survey, researcher, project),
                                 study_priority = study_priorities(survey, researcher, project),
                                 apply_priority = applied_priority(survey, study, researcher, project, study_priority),
                                 already_answered = NULL) {
  default_arrangement = get("default_arrangement", envir = tidyq2_globals)
  stopifnot(length(arrangement_order) == length(default_arrangement),
            all(default_arrangement %in% arrangement_order))

  names(arrangement_order) <- NULL

  questions = survey_question %>%
    filter(! aspect %in% ignored_aspects,
           ! question %in% ignored_questions)

  aspects = subject_aspect
  events = survey_event %>%
    filter(! event %in% ignored_events,
           ! aspect %in% ignored_aspects)

  s = study

  study_events = study_event %>%
    filter(study %in% s)

  study_subjects = study_subject %>%
    filter(study %in% s,
           ! subject %in% ignored_subjects)

  study_situations = study_situation %>%
    filter(study %in% s,
           ! situation %in% ignored_situations,
           ! type %in% ignored_types)

  study_aspects = study_aspect %>%
    filter(study %in% s,
           ! aspect %in% ignored_aspects)

  initial =
    questions %>%
    inner_join(aspects, by = "aspect") %>%
    inner_join(events, by = "aspect") %>%
    inner_join(study_subjects, by = "type") %>%
    inner_join(study_events, by = c("study", "event")) %>%
    inner_join(study_situations, by = c("study", "type")) %>%
    inner_join(study_aspects, by = c("study", "aspect"))

  if(nrow(initial) == 0) {
    return(initial)
  }

  apply_priority_unless_supplied = function(x, category, supplied = NULL) {
    if(is.null(supplied) || category %in% c("question", "subject", "study")) {
      apply_priority(x, category)
    } else {
      factor(x, levels = supplied, ordered = TRUE)
    }
  }

  if(!is.null(already_answered)) {
    aa_join_by = c("question", "subject", "aspect", "event", "situation", "type", "study")
    stopifnot(is.data.frame(already_answered),
              all(aa_join_by %in% names(already_answered)))
    initial <- initial %>%
      anti_join(already_answered, by = aa_join_by)
  }

  reordered = initial %>%
    mutate(type   = apply_priority_unless_supplied(type,   "type",   prioritized_types),
           aspect = apply_priority_unless_supplied(aspect, "aspect", prioritized_aspects),
           event  = apply_priority_unless_supplied(event,  "event",  prioritized_events),
           situation = apply_priority_unless_supplied(situation, "situation", prioritized_situations),
           subject = apply_priority(subject, "subject"),
           question = apply_priority(question, "question"))

  # message("Reordered type levels: ", paste(levels(reordered$type), collapse = ", "))
  # message("Reordered event levels: ", paste(levels(reordered$event), collapse = ", "))
  # message("Reordered aspect levels: ", paste(levels(reordered$aspect), collapse = ", "))
  # message("Reordered situation levels: ", paste(levels(reordered$situation), collapse = ", "))

  reordered %>%
    arrange(across(unname(arrangement_order))) %>%
    mutate(type = as.character(type),
           aspect = as.character(aspect),
           event = as.character(event),
           situation = as.character(situation),
           subject = as.character(subject),
           question = as.character(question),
           record = row_number()) %>%
    select(record, everything())
}

#' Survey studies data for the tidyq2 shiny app.
#' @inheritParams survey_questions
#' @return Character.
survey_studies_data = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  studies = survey_studies(survey, researcher, project)
  priority = study_priorities(survey, researcher, project)
  priority <- filter(priority, category == "study")
  if(nrow(priority) == 0) {
    p = pull_unique(studies, "study")
    setNames(p, standard_rename(p))
  } else {
    priority = select(priority, study = domain, priority)
    p = pull_prioritized(studies, priority, col_name = "study")
    setNames(p, standard_rename(p))
  }
}

#' Survey situations data for the tidyq2 shiny app.
#'
#' @param study Character study name within the survey.
#' @inheritParams survey_questions
#' @importFrom dplyr filter select distinct
#' @return Character.
survey_situations_data = function(survey, study, researcher = tidy_researcher(), project = tidy_project(),
                                  ignored_events = character(), ignored_types = character(),
                                  ignored_aspects = character(),
                                  study_situations = studied_situations(survey, researcher, project),
                                  survey_events = realizable_events(survey, researcher, project),
                                  study_aspects = studied_aspects(survey, researcher, project),
                                  study_events = studied_events(survey, researcher, project),
                                  study_priority = study_priorities(survey, researcher, project)) {
  aspects = study_aspects
  revents = survey_events %>%
    select(event, aspect) %>%
    distinct()
  events = study_events
  s = study
  situations =
    study_situations %>%
    filter(study == s) %>%
    inner_join(aspects, by = "study") %>%
    inner_join(events, by = c("study")) %>%
    inner_join(revents, by = c("event", "aspect")) %>%
    filter(! type %in% ignored_types,
           ! event %in% ignored_events,
           ! aspect %in% ignored_aspects) %>%
    select(names(study_situations))

  priority = study_priority
  priority <- filter(priority, category == "situation")
  if(!is.null(study)) {
    s = study
    situations <- filter(situations, study %in% s)
    priority <- filter(priority, study %in% s)
  }
  priority <- select(priority, study, situation = domain, priority)
  if(nrow(priority) == 0) {
    p = pull_unique(situations, "situation")
    setNames(p, p)
  } else {
    p = pull_prioritized(situations, priority, "situation")
    setNames(p, p)
  }
}

#' Survey studies data for the tidyq2 shiny app.
#'
#' TODO:
#'
#' Consider whether it would be better to just create a studied_types table instead of
#' relying on the subjects table.
#'
#' @param study Character study name.
#' @param study_priority Data Frame like that created from \code{\link{study_priorities}}.
#' @param study_subject Data Frame like that created from \code{\link{studied_subjects}}.
#' @inheritParams survey_questions
#' @importFrom dplyr filter distinct select
#' @importFrom magrittr %>%
#' @return Character.
survey_types_data = function(survey, study, researcher = tidy_researcher(), project = tidy_project(),
                             study_priority = study_priorities(survey, researcher, project),
                             study_subject = studied_subjects(survey, researcher, project)) {
  s = study
  types = study_subject %>%
    select(study, type) %>%
    distinct()

  priority = study_priority
  priority <- filter(priority, category == "type")

  types <- filter(types, study %in% s)
  priority <- filter(priority, study %in% s)

  priority <- select(priority, study, type = domain, priority)
  if(nrow(priority) == 0) {
    p = pull_unique(types, "type")
    setNames(standard_rename(p), p)
  } else {
    p = pull_prioritized(types, priority, "type")
    setNames(standard_rename(p), p)
  }
}

#' Find the events applicable to a session after filtering.
#'
#' TODO:
#'
#' Check on change to the realizable_events template.
#' @inheritParams survey_questions
#' @param study Character(1) study name.
#' @param ignored_aspects(1) aspect name.
#' @param study_events Data Frame studied_events so that it might be cached.
#' @param survey_eents Data Frame realizable_events.
#' @importFrom dplyr filter inner_join distinct
#' @importFrom magrittr %>%
#' @return Data Frame
survey_events_applicable = function(survey, study, researcher = tidy_researcher(), project = tidy_project(),
                                    ignored_aspects = character(),
                                    ignored_events = character(),
                                    study_events = studied_events(survey, researcher, project),
                                    survey_events = realizable_events(survey, researcher, project)) {
  s = study
  study_events %>%
    filter(study == s) %>%
    inner_join(survey_events %>% select(event, aspect) %>% distinct(), by = "event") %>%
    filter(! aspect %in% ignored_aspects,
           ! event %in% ignored_events) %>%
    distinct()
}

#' Survey aspects data for the tidyq2 shiny app.
#' @param study Character study name.
#' @inheritParams survey_questions
#' @importFrom dplyr filter
#' @return Character.
survey_aspects_data = function(survey, study, researcher = tidy_researcher(), project = tidy_project(),
                               ignored_types = character(),
                               ignored_events = character(),
                               ignored_situations = character(),
                               ignored_aspects = character(),
                               applicable_events = survey_events_applicable(survey, study, researcher, project,
                                                                            ignored_aspects = ignored_aspects,
                                                                            ignored_events = ignored_events),
                               applicable_questions =
                                 survey_questions_applicable(survey, study, researcher, project,
                                                             ignored_types = ignored_types,
                                                             ignored_events = ignored_events,
                                                             ignored_situations = ignored_situations,
                                                             ignored_aspects = ignored_aspects),
                               study_aspects = studied_aspects(survey, researcher, project),
                               study_priority = study_priorities(survey, researcher, project),
                               study_situations = studied_situations(survey, researcher, project)) {
  questions = applicable_questions
  qaspects = questions %>% select(aspect) %>% distinct()
  situations = study_situations

  s = study
  aspects =
    study_aspects %>%
      filter(study == s) %>%
      inner_join(situations, by = c("study")) %>%
      inner_join(applicable_events, by = c("study", "aspect")) %>%
      inner_join(qaspects, by = "aspect") %>%
      filter(! aspect %in% ignored_aspects,
             ! situation %in% ignored_situations,
             ! type %in% ignored_types,
             ! event %in% ignored_events) %>%
      select(names(study_aspects)) %>%
      distinct()

  priority = study_priority
  priority <- filter(priority, category == "aspect")
  if(!is.null(study)) {
    s = study
    aspects <- filter(aspects, study %in% s)
    priority <- filter(priority, study %in% s)
  }
  priority <- select(priority, study, aspect = domain, priority)
  priority <- semi_join(priority, qaspects, by = "aspect")
  if(nrow(priority) == 0) {
    p = pull_unique(aspects, "aspect")
    setNames(standard_rename(p), p)
  } else {
    p = pull_prioritized(aspects, priority, "aspect")
    setNames(standard_rename(p), p)
  }
}

#' Survey subjects data for the tidyq2 shiny app.
#' @param study Character study name.
#' @inheritParams survey_questions
#' @importFrom dplyr filter
#' @return Character.
survey_subjects_data = function(survey, study = NULL, researcher = tidy_researcher(), project = tidy_project()) {
  subjects = studied_subjects(survey, researcher, project)
  priority = study_priorities(survey, researcher, project)
  priority <- filter(priority, category == "subject")
  if(!is.null(study)) {
    s = study
    subjects <- filter(subjects, study %in% s)
    priority <- filter(priority, study %in% s)
  }
  priority <- select(priority, study, subject = domain, priority)
  if(nrow(priority) == 0) {
    pull_unique(subjects, "subject")
  } else {
    pull_prioritized(subjects, priority, "subject")
  }
}

#' Standard renaming scheme for showing things in an app.
#' @param x Character.
standard_rename = function(x) {
  x <- gsub(pattern = "[_-]+", replacement = " ", x)
  tools::toTitleCase(x)
}

#' Extract data describing questions for use in the shiny app.
#'
#' This needs to be able to react to the ignored elements in the prioritization.
#'
#' It's easy to react to the ignored aspects because there is an aspect
#' column already in the questions data frame. The only way I know to go beyond
#' that is to bring in the rest.
#'
#' @param study Character(1) study name.
#' @param ignored_aspects Character names of ignored aspects.
#' @param ignored_events Character names of ignored events.
#' @param ignored_situations Character names of ignored situations.
#' @param ignored_types Character names of ignored subject types.
#' @inheritParams survey_questions
#' @importFrom dplyr pull group_split
survey_questions_data = function(survey,
                                 study,
                                 researcher = tidy_researcher(),
                                 project = tidy_project(),
                                 ignored_aspects = character(),
                                 ignored_events = character(),
                                 ignored_situations = character(),
                                 ignored_types = character(),
                                 applicable_questions =
                                   survey_questions_applicable(survey, study, researcher, project,
                                                               ignored_aspects = ignored_aspects,
                                                               ignored_events = ignored_events,
                                                               ignored_situations = ignored_situations,
                                                               ignored_types = ignored_types),
                                 study_priority = study_priorities(survey, researcher, project)) {
  questions = applicable_questions
  s = study
  priority = study_priority
  priority <- filter(priority, category == "question")
  if(!is.null(study)) {
    priority <- filter(priority, study %in% s)
    questions <- mutate(questions, study = s)
  } else {
    questions <- mutate(questions, study = "grail")
  }
  xs = group_split(questions, aspect)
  aspect_names = vapply(xs, function(x) first(pull(x, "aspect")), "name")
  if(nrow(priority) == 0) {
    ys = lapply(xs, function(x) setNames(x$question, x$phrasing))
    setNames(ys, aspect_names)
  } else {
    ys =
      lapply(xs, function(x) {
        y = tibble(question = pull_prioritized(x, priority, "question"),
                   order    = seq_along(question))
        x <- left_join(x, y, by = "question")
        x <- arrange(x, order)
        setNames(x$question, x$phrasing)
      })
    setNames(ys, aspect_names)
  }
}

#' See actually studied aspects in surveys.
#'
#' @inheritParams survey_questions
#' @return Data Frame
#' @importFrom tidyfs tidy_project
#' @export
interesting_aspects = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query("subject/aspects", project, survey, researcher)
}

#' See the current set of answer forms.
#'
#' These forms provide answers for respondents to fill out.
#'
#' @inheritParams survey_questions
#' @return Data Frame
#' @importFrom tidyfs tidy_project
#' @export
survey_answer_forms = function(survey, researcher = tidy_researcher(), project = tidy_project()) {
  survey_table_query(path = "answer/forms", project = project, survey = survey, researcher = researcher)
}

#' Create a temporary save location for survey submissions.
#'
#' We could call this a dropbox.
#'
#' The idea being that to minimize the chance of inappropriately overwriting
#' data we first save it locally, and then batch upload new submissions every
#' few seconds and on browser window close.
#' @param survey Character(1).
#' @param destination_root Character(1).
#' @return Character(1) path to dropbox directory.
distinct_session = function(survey, destination_root = path.expand("~/tidy/survey/dropbox")) {
  stopifnot(length(destination_root) == 1, length(survey) == 1)
  time = as.integer(Sys.time())
  file.path(destination_root, survey, time)
}

#' Find the survey name in the session dropbox.
#'
#' This function is part of an experimental attempt to dropbox.
#' @param dropbox Character.
#' @return Character.
survey_name = function(dropbox) {
  basename(dirname(dirname(dropbox)))
}

#' Show all surveys associated with a project.
#' @param project Character(1) project name.
#' @importFrom dplyr bind_rows
#' @importFrom tibble tibble
#' @export
all_surveys = function(project = tidy_project()) {
  old = set_tidy_project(project)
  on.exit(set_tidy_project(old))
  pusers = project_users(project)
  bind_rows(lapply(pusers, function(puser) {
    path = file.path(user_folder(puser), "shiny/survey")
    if(dir.exists(path)) {
      srvy = list.dirs(path, full.names = FALSE, recursive = FALSE)
      tibble(owner = puser, survey = srvy)
    } else {
      tibble()
    }
  }))
}

#' Find complete tidyq2 surveys across all tidy projects.
#' @param projects Character enumeration of tidy projects.
#' @return Data Frame.
#' @importFrom dplyr bind_rows bind_cols
#' @importFrom tibble tibble
#' @export
complete_surveys_across_all_projects = function(projects = tidy_project_list()) {
  skel = tibble(project = character(), owner = character(), survey = character())
  if(length(projects) == 0) {
    return(skel)
  }
  bind_rows(lapply(projects, function(p) {
    comp = try(complete_surveys(p), silent = TRUE)
    if(is.data.frame(comp)) {
      bind_cols(tibble(project = p), comp)
    } else {
      skel
    }
  }))
}

#' Return the survey path.
#' @param path Character path list from output of \code{table_paths}.
survey_path = function(survey, path) {
  file.path("shiny/survey", survey, path)
}

#' Return the survey template path.
#'
#' This just doesn't have the actual survey in it.
#' @param path Character path list from output of \code{table_paths}.
survey_template_path = function(path) {
  file.path("shiny/survey", path)
}

required_tidyq2_tables = function(survey) {
  rtab = get("required_tables", envir = tidyq2_globals)
  survey_path(survey, rtab)
}

#' Return the list of required template paths.
#'
#' Note that these are full tidy paths, not survey paths which drop the shiny/survey/PROJECT chunk.
#' @return Character required tidy template paths.
#' @export
required_tidyq2_templates = function() {
  rtab = get("required_tables", envir = tidyq2_globals)
  survey_template_path(rtab)
}

#' Test whether the given survey has the required tidyq2 tables.
#' @param survey Character(1).
#' @param path Character(1) table paths generated through \code{table_paths}.
#' @return Logical(1).
has_required_tidyq2_tables = function(survey, path) {
  rpath = required_tidyq2_tables(survey)
  all(rpath %in% path)
}

#' Test whether the given survey has the required tidyq2 tables.
#'
#' @param survey Character(1).
#' @param path Character(1) table paths generated through \code{table_paths}.
#' @return Logical(1).
has_required_tidyq2_templates = function(path, verbose = FALSE) {
  rpath = required_tidyq2_templates()
  test = all(rpath %in% path)
  if(!test && verbose) {
    warning("Missing the templates:\n", paste(rpath[which(! rpath %in% path)], collapse = ",\n"))
  }
  test
}

#' The code used to get templates in \code{\link{potential_surveys}}.
#' @param project Character(1).
#' @param owner Character(1).
#' @importFrom tidyfs loc_rest loc_but_tail
#' @return Character.
potential_surveys_templates = function(project, owner) {
  stopifnot(length(owner) == 1)
  own = owner
  idx = index_tables(location = "template/shiny/survey", owner = own)
  x = table_paths(include = "header", table_index = idx)
  loc_rest(loc_but_tail(x))
}

#' Search for complete surveys which could be displayed within the app.
#' @param project Character(1).
#' @importFrom magrittr %>%
#' @importFrom tidyfs table_paths loc_rest loc_but_tail
#' @importFrom tibble tibble
#' @importFrom dplyr bind_rows bind_rows
#' @export
potential_surveys = function(project = tidy_project()) {
  candidates = all_surveys(project)
  if(nrow(candidates) == 0) {
    return(tibble(owner = character(),
                  survey = character(),
                  has_tables = logical(),
                  has_templates = logical()))
  }
  old = set_tidy_project(project)
  on.exit(set_tidy_project(old))
  p = project
  owners = candidates %>% pull(owner) %>% unique()
  tbls = lapply(owners, function(own) {
    idx = index_tables(location = "shiny/survey", owner = own)
    table_paths(table_index = idx)
  })
  names(tbls) <- owners
  tmps = lapply(owners, function(own) {
    # table_paths
    idx = index_tables(location = "template/shiny/survey", owner = own)
    x = table_paths(included = "header", table_index = idx)
    loc_rest(loc_but_tail(x))
  })
  names(tmps) <- owners
  checks = bind_rows(lapply(seq_len(nrow(candidates)), function(i) {
    o = candidates[i,"owner",drop=TRUE]
    s = candidates[i,"survey", drop=TRUE]
    if(is.na(o) || is.na(s)) {
      tibble(has_tables = logical(),
             has_templates = logical())
    } else {
      tibble(has_tables = has_required_tidyq2_tables(s, tbls[[o]]),
             has_templates = has_required_tidyq2_templates(tmps[[o]]))
    }
  }))
  bind_cols(candidates, checks)
}

#' Show complete surveys which can be viewed from the app.
#' @param project Character(1).
#' @return Data Frame.
#' @importFrom dplyr filter select
#' @importFrom magrittr %>%
#' @export
complete_surveys = function(project = tidy_project()) {
  potential_surveys(project) %>%
    filter(has_templates, has_tables) %>%
    select(-has_templates, -has_tables)
}

#' Researchers who can serve a survey.
#' @param project Character(1).
#' @export
survey_researchers = function(project = tidy_project()) {
  comp = complete_surveys(project)
  unique(comp$owner)
}

#' Answer forms for questions.
#'
#' TODO:
#'
#' As it is implemented, the answer form parameters have to be hard
#' coded. Another template would have to be defined that dropped the
#' order and setting columns in favor of a loader column which when
#' executed would provide the necessary data in the order it is returned.
#' However, to be really useful, these loader functions need to be able
#' to access common survey variables. So, they would need to be higher
#' order functions which returned functions which take specifically named
#' variables.
#'
#' TODO:
#'
#' It is left implicit in this interface that \code{renderUI} is used to render
#' the part of the form and \code{uiOutput} is used to display it. Another table
#' could be defined which specifies how to render and output the interface.
#' @param survey Character(1).
#' @param researcher Character(1).
#' @param expand Function which takes the dynamic table and executes the functions
#'    within the context of the current question.
#' @param static_only Logical(1).
#' @importFrom dplyr mutate left_join
#' @importFrom magrittr %>%
#' @return Data Frame
#' @export
answer_forms = function(survey, researcher = tidy_researcher(),
                        project = tidy_project(), expand = NULL, static_only = TRUE) {
  static =
    survey_table_query("answer/forms", project, survey, researcher)

  if(static_only) {
    return(static)
  }
  render =
    survey_table_query("answer/form/renders", project, survey, researcher)

  if(is.null(expand)) {
    out = left_join(static, render, by = c("form", "part", "interface")) %>%
      mutate(input  = ifelse(is.na(input), "renderUI", input),
             output = ifelse(is.na(output), "uiOutput", output))
    return(out)
  }
  # TODO:
  # Write a make_expander function which will take in as arguments common
  # app state and use them to return a function which will pass those arguments
  # to the loader functions which will fill in the data dynamically for the
  # particular question.
  dynamic =
    survey_table_query("answer/form/loaders", project, survey, researcher)

  dynamic <- expand(dynamic)

  static %>%
    left_join(dynamic) %>%
    left_join(render) %>%
    mutate(input  = ifelse(is.na(input), "renderUI", input),
           output = ifelse(is.na(output), "uiOutput", output))
}

#' Return the currently provided answer submissions.
#'
#' Having easy access to this table will facilitate lots of nice functionality.
#'
#' For example, this makes it easy to optionally stop showing contextualized questions
#' which others have already answered.
#'
#' @inheritParams survey_questions
#' @return Data Frame.
#' @export
survey_answer_submissions = function(survey, researcher = tidy_researcher(), project = tidy_project(), confirmed_only = TRUE) {
  confirmed = survey_table_query("answer/submissions", project, survey, researcher)
  if(confirmed_only) {
    return(confirmed)
  }
  message("Polling waiting submissions!")
  session_paths = list.dirs(loc_path(file.path("shiny/survey", survey, "session"), owner = researcher, as_directory = TRUE), full.names = TRUE)
  n = length(session_paths)
  if(n == 0) {
    return(confirmed)
  }
  waiting = bind_rows(lapply(session_paths, function(session_path) {
    path = file.path(session_path, "answer/submissions.csv")
    if(file.exists(path)) {
      read_table(path, tmp_path = template_path("submissions", "template/shiny/survey/answer", owner = researcher))
    }
  }))
  bind_rows(confirmed, waiting)
}

#' Make an answer and write it to tidy data data.
#'
#' @inheritParams survey_questions
#' @param answer Character answered value by respondent.
#' @param record Data Frame record for the current question.
#' @param respondent Character(1) user id for the respondent (e.g. account as seen by Shiny)
#' @param researcher Character(1) user id from the researcher (e.g. account as seen by Shiny)
#' @param project Character(1) name of the tidy project.
#' @param drop_box Character(1) UNIX epoch timestamp defining the respondents survey session.
#' @param return_submission Logical(1).
#' @return Data Frame.
#' @importFrom tibble tibble
#' @export
submit_answer = function(survey, drop_box, answer, record,
                         respondent = user(),
                         researcher = tidy_researcher(),
                         project = tidy_project(),
                         return_submission = FALSE) {
  stopifnot(!is.null(names(answer)),
            all(names(answer) != ""),
            is.data.frame(record),
            all(c("study", "aspect", "phrasing", "type", "event", "situation", "subject", "question") %in%
                  names(record)))

  stamp = as.integer(Sys.time())
  submit =
    tibble(submitted = stamp, respondent = respondent,
           study = record$study, aspect = record$aspect,
           phrasing = record$phrasing, type = record$type,
           event = record$event, situation = record$situation,
           subject = record$subject, question = record$question,
           part = names(answer), order = seq_along_name(answer),
           answer = as.character(unname(answer)))

  save_to_disk(data = submit,
               drop_box = drop_box,
               survey = survey,
               researcher = researcher,
               project = project)

  if(return_submission) {
    return(submit)
  }
  message("Answer submitted but not returned!")
}

whoami = function () {
  Sys.info()[["user"]]
}

#' Save a data frame to disk.
#'
#' This places the submissions in the tidy project under the selected
#' survey under the appropriate researcher if run from frdtidy. Otherwise,
#' it places the submissions inside a folder local to the current app
#' user. This location is ~/tidy/dropbox/{survey}/session/{dropbox}.
#'
#' @param data Data Frame.
#' @param drop_box Integer defaulting to the current time in UNIX format.
#' @param survey Character(1) survey name.
#' @param researcher Character(1) researcher name.
#' @param project Character(1) name of the project.
#' @importFrom tidyfs write_table set_tidy_project user_folder
save_to_disk = function(data, drop_box, survey, researcher, project) {
  old = set_tidy_project(project)
  on.exit(set_tidy_project(old))
  dbox = if(whoami() == "frdtidy") {
    file.path(user_folder(owner = researcher), "shiny/survey", survey, "session", drop_box)
  } else {
    file.path(path.expand("~/tidy/dropbox"), survey, "session", drop_box)
  }
  save_to = file.path(dbox, "answer/submissions.csv")
  d = dirname(save_to)
  if(!dir.exists(d)) {
    old_mode = Sys.umask(mode = "027")
    on.exit(Sys.umask(old_mode), add = TRUE)
    dir.create(d, recursive = TRUE)
  } # chgrp -v +44648 1624462118
  if(file.exists(save_to)) {
    write_table(data, path = save_to, append = TRUE, extension = "csv")
  } else {
    write_table(data, path = save_to, extension = "csv")
  }
  system(paste("chmod -R g+rX", d),
         wait = FALSE,
         ignore.stderr = TRUE,
         ignore.stdout = TRUE)
  # TODO: Operation is not permitted for changing groups! This appears
  # to be an NFS limitation.
  system(paste0("chgrp -R tidy_", project, " ", d),
         wait = FALSE,
         ignore.stderr = TRUE,
         ignore.stdout = TRUE)
}

#' Return the shiny survey templates found.
#' @param project Character(1)
#' @param owners Character.
#' @return List(Character)
survey_templates_found = function(project = tidy_project(), owners = project_users(project)) {
  tmps = lapply(owners, function(own) {
    idx = index_tables(location = "template/shiny/survey", owner = own)
    x = table_paths(include = "header", table_index = idx)
    if(length(x) == 0) {
      return(NULL)
    }
    y = loc_but_tail(x)
    z = loc_rest(y)
  })
  names(tmps) <- owners
  Filter(Negate(is.null), tmps)
}

#' Check for which templates are available for the project.
#'
#' TODO:
#'
#' There is a discrepancy between this and has_tidyq2_templates.
#' @param project Character(1) tidy project.
#' @return Data Frame
#' @importFrom dplyr bind_rows filter
#' @importFrom tidyfs loc_rest loc_but_tail
#' @importFrom tibble tibble
#' @importFrom magrittr %>%
#' @export
missing_templates = function(project = tidy_project(), owners = project_users(project)) {
  tmps = survey_templates_found(project, owners)
  bind_rows(lapply(seq_along(tmps), function(i) {
    tmp = tmps[[i]]
    has_required_tidyq2_templates(tmp, verbose = TRUE)
    nm = names(tmps)[i]
    x = file.path("shiny/survey", tidyq2_globals$required_tables) %in% tmp %>%
      setNames(tidyq2_globals$required_tables)
    tibble(owner = nm, template = names(x), available = x)
  })) %>%
    arrange(owner, !available)
}

#' Something about missing templates really doesn't work.
#'
#' This function works and explains what is missing.
#' @param project Character(1)
#' @param owner Character(1)
#' @return Character.
really_missing_templates = function(project, owner) {
  x = potential_surveys_templates(project, owner)
  r = required_tidyq2_templates()
  r[! r %in% x]
}

#' Helper function to query the shiny survey tables.
#' @param path Character(1).
#' @param project Character(1).
#' @param survey Character(1).
#' @param researcher Character(1).
#' @param upload Logical(1).
#' @param upload_data Data Frame.
#' @param upload_zero Logical(1) whether to tolerate uploading an empty table. Defaults to FALSE.
#' @importFrom dplyr select
#' @importFrom magrittr %>%
#' @importFrom tidyfs explore project_users set_tidy_project tidy_copy_to
#' @return Data Frame.
#' @export
survey_table_edit = function(survey, path, focus = NULL, value = NULL, project = tidy_project(), upload = FALSE, upload_data = NULL, upload_zero = FALSE) {
  researcher = user()
  old = set_tidy_project(project)
  on.exit(set_tidy_project(old))
  stopifnot(length(researcher) == 1,
            researcher %in% project_users(project),
            length(path) == 1,
            length(survey) == 1)

  x = file.path("shiny/survey", survey, path)
  if(is.null(upload_data)) {
    result =
      explore(path = x,
              default_owner = researcher, owner = researcher,
              drop_after = "survey")

    working = result %>%
      select(-one_of("owner")) %>%
      suppressWarnings()

    change = edit_data(working, focus, value, add_observations = TRUE)
    result <- match_types(working, change)
  } else {
    result = upload_data
  }
  if(upload) {
    if(is.null(upload_data)) {
      stopifnot("Uploading would break the template!" = all(names(result) == names(working)))
    }
    if(nrow(result) == 0 && !upload_zero) {
      stop("The replacement table would have zero rows if uploaded. Aborting!")
    }
    tidy_copy_to(result, path = x, overwrite = TRUE)
  }
  result
}

#' Sequentially go through and edit each table in the survey.
#' @param survey Character(1).
#' @param paths Character survey paths to tables to edit. These paths drop the /shiny/survey/PROJECT part.
#' @param project Character(1) project name.
#' @param upload Logical(1) whether to upload data to the tidy project if "Done" is pressed.
#' @export
survey_table_edit_each = function(survey, paths = loc_rest(required_tidyq2_templates(), n = 2), project = tidy_project(), upload = TRUE) {
  for(path in paths) {
    message("Editing ", paste0("[", path, "]:"))
    try(survey_table_edit(survey, path, project = project, upload = upload), silent = TRUE)
  }
}

#' Get survey paths
#' @importFrom tidyfs index_tables with_project
survey_paths = function(project_name, survey) {
  with_project(project_name)({
    table_paths(exclude = c("submissions", "header"),
                table_index = index_tables(location = file.path("shiny/survey", survey),
                                           owner = user()))
  })
}

#' Get column counts
#' @importFrom tidyfs table_path table_columns
column_counts = function(paths) {
  full = vapply(paths, function(path) table_path(basename(path), dirname(path), user()), "")
  table_columns(full)
}
