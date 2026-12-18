survey
study
researcher = tidy_researcher()
project = tidy_project()
all_questions  = survey_questions(survey, researcher, project)
all_situations = studied_situations(survey, researcher, project)
all_events = studied_events(survey, researcher, project)
all_aspects = studied_aspects(survey, researcher, project)
ignored_aspects = character()
ignored_situations = character()
ignored_events = character()
ignored_types = character()

#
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
