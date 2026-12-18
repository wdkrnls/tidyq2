set_project("demo")
survey = "grail"
study = "crossing the bridge"

set_project("proj1")
survey = "survey_name"
study = "study_name"

researcher = tidy_researcher()
project = tidy_project()
ignored_types = character()
ignored_events = character()
ignored_situations = character()
ignored_aspects = character()

applicable_events = survey_events_applicable(survey, study, researcher, project,
                                             ignored_aspects = ignored_aspects,
                                             ignored_events = ignored_events)

# TODO: there really needs to be an easy way of checking whether the data is
# of the right shape. This succeeds for proj1, but fails for proj2. Why?
applicable_questions =
  survey_questions_applicable(survey, study, researcher, project,
                              ignored_types      = ignored_types,
                              ignored_events     = ignored_events,
                              ignored_situations = ignored_situations,
                              ignored_aspects    = ignored_aspects)

study_aspects = studied_aspects(survey, researcher, project)
study_priority = study_priorities(survey, researcher, project)
study_situations = studied_situations(survey, researcher, project)

questions = applicable_questions
qaspects = questions %>% select(aspect) %>% distinct()
aspects = study_aspects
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
