pull_prioritized(studied_events("grail") %>% filter(study == "crossing the bridge"),
                 study_priorities("grail") %>%
                   filter(category == "event", study == "crossing the bridge") %>%
                   select(study, event = domain, priority),
                 col_name ="event")
