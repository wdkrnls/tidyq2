library(tidyfs)
library(tidyq2)
demo_survey = "grail"
demo_study  = "crossing the bridge"

researcher = tidy_researcher()
set_project("demo")

project = tidy_project()
ignored_types = character()
ignored_events = character()
ignored_situations = character()
ignored_aspects = character()

demo_applicable_events = survey_events_applicable(demo_survey, demo_study, researcher, project,
                                                 ignored_aspects = ignored_aspects,
                                                 ignored_events = ignored_events)

# TODO: there really needs to be an easy way of checking whether the data is
# of the right shape. This succeeds for demo, but fails for other. Why?
demo_applicable_questions =
  survey_questions_applicable(demo_survey, demo_study, researcher, project,
                              ignored_types      = ignored_types,
                              ignored_events     = ignored_events,
                              ignored_situations = ignored_situations,
                              ignored_aspects    = ignored_aspects)

demo_study_aspects = studied_aspects(demo_survey, researcher, project)
demo_study_priority = study_priorities(demo_survey, researcher, project)
demo_study_situations = studied_situations(demo_survey, researcher, project)

demo_questions = demo_applicable_questions
demo_qaspects = demo_questions %>% select(aspect) %>% distinct()
demo_aspects = demo_study_aspects
demo_situations = demo_study_situations

researcher = tidy_researcher()
set_project("other")

project = tidy_project()
ignored_types = character()
ignored_events = character()
ignored_situations = character()
ignored_aspects = character()

other_applicable_events = survey_events_applicable(other_survey, other_study, researcher, project,
                                                 ignored_aspects = ignored_aspects,
                                                 ignored_events = ignored_events)

# TODO: there really needs to be an easy way of checking whether the data is
# of the right shape. This succeeds for demo, but fails for other surveys. Why?
other_applicable_questions =
  survey_questions_applicable(other_survey, other_study, researcher, project,
                              ignored_types      = ignored_types,
                              ignored_events     = ignored_events,
                              ignored_situations = ignored_situations,
                              ignored_aspects    = ignored_aspects)

other_study_aspects = studied_aspects(other_survey, researcher, project)
other_study_priority = study_priorities(other_survey, researcher, project)
other_study_situations = studied_situations(other_survey, researcher, project)

other_questions = other_applicable_questions
other_qaspects = other_questions %>% select(aspect) %>% distinct()
other_aspects = other_study_aspects
other_situations = other_study_situations

