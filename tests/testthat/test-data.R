test_that("Survey data loads fine", {
  if(using_legacy_centralized_system()) {
    set_project("demo")
    grail_questions = survey_questions("grail")
    expect_true(nrow(grail_questions) > 0)

    grail_sit = studied_situations("grail")
    expect_true(nrow(grail_sit) > 0)
    expect_identical(names(grail_sit), c("study", "type", "situation"))

    grail_event = studied_events("grail")
    expect_true(nrow(grail_event) > 0)
    expect_identical(names(grail_event), c("study", "event"))

    subj_aspect = interesting_aspects("grail")
    expect_true(nrow(subj_aspect) > 0)

    expect_true(is.data.frame(survey_questions_stack("grail", "crossing the bridge")))
  }
})
