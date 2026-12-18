# for demo
set_project("demo")
survey = "grail"
study  = "crossing the bridge"

#
set_project("proj1")
survey = "survey_name"
study = "study_name"

researcher = tidy_researcher()
project = tidy_project()
prioritized_aspects = NULL
prioritized_events = NULL
prioritized_types = NULL
prioritized_situations = NULL
ignored_aspects = character()
ignored_events = character()
ignored_types = character()
ignored_situations = character()
ignored_subjects = character()
ignored_questions = character()
arrangement_order = get("default_arrangement", envir = tidyq2_globals)
survey_question = survey_questions(survey, researcher, project)
subject_aspect = interesting_aspects(survey, researcher, project)
survey_event = realizable_events(survey, researcher, project)
study_subject = studied_subjects(survey, researcher, project)
study_event = studied_events(survey, researcher, project)
study_situation = studied_situations(survey, researcher, project)
study_aspect = studied_aspects(survey, researcher, project)
study_priority = study_priorities(survey, researcher, project)
apply_priority = applied_priority(survey, study, researcher, project, study_priority)
already_answered = NULL
default_arrangement = get("default_arrangement", envir = tidyq2_globals)

stopifnot(length(arrangement_order) == length(default_arrangement),
          all(default_arrangement %in% arrangement_order))

names(arrangement_order) <- NULL

questions = survey_question %>%
  filter(! aspect   %in% ignored_aspects,
         ! question %in% ignored_questions)

aspects = subject_aspect
events = survey_event %>%
  filter(! event  %in% ignored_events,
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

