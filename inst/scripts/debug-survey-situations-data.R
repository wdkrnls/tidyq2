survey = "grail"
study = "crossing the bridge"
researcher = tidy_researcher()
project = tidy_project()
ignored_events = character()
ignored_types = character()
ignored_aspects = character()
study_situations = studied_situations(survey, researcher, project)
survey_events = realizable_events(survey, researcher, project)
study_aspects = studied_aspects(survey, researcher, project)
study_events = studied_events(survey, researcher, project)
study_priority = study_priorities(survey, researcher, project)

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
  select(names(situations))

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
