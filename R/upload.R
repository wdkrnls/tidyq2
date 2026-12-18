

#' Helper function to handle uploading templates.
#'
#' It follows the pattern I was following in making these survey template uploaders.
#' I placed surveys under \code{shiny/survey}. Of course, look under \code{template}
#' first since these are headers.
#' @param project Character(1) tidy project.
#' @param path Character(1) tidy path.
#' @param skeleton Data Frame table skeleton.
#' @param description Character descriptions.
#' @return Nothing.
#' @importFrom magrittr %>%
#' @importFrom tidyfs tidy_copy_header_to set_tidy_project make_template_header
#' @keywords internal
survey_templates_upload_helper = function(project, path, skeleton, description) {
  old = set_tidy_project(project)
  on.exit(set_tidy_project(old))
  skeleton %>%
    make_template_header(desc = description) %>%
    tidy_copy_header_to(path = file.path("shiny/survey", path), overwrite = TRUE)
}

#' The skeleton for the subject types template.
#' @family Survey subject types
#' @return Data Frame with zero rows.
#' @importFrom tibble tibble
subject_types_skeleton = function() {
  tibble(type = character(),
         description = character())
}

#' Upload the subject types definitions template.
#'
#' 1. type
#' 2. description
#'
#' This table helps clarify what types of objects are of interest in the survey.
#'
#' It gives descriptions of these types to help the researcher relate them back to reality
#' and assigns them a "symbol" which is reusable across the survey.
#'
#' Following the notion of an entity component system framework, these types are flat bags of
#' aspects. In other words, unlike with the ontologies found in the Semantic web, types don't
#' try to exhaustively define objects. They focus just on those salient aspects of interest in
#' the present study.
#' @param project Character(1) tidy project.
#' @family Survey template uploaders
#' @family Survey subject types
#' @export
upload_subject_types_header = function(project = tidy_project) {
  skel = subject_types_skeleton()
  survey_templates_upload_helper(project, path = "subject/types", skeleton = skel,
                                 description =
                                   c("Type of the subject.", "Description of the subject type."))
}

#' Static answer forms skeleton.
#' @family Survey static answer forms
answer_forms_skeleton = function() {
  tibble(form = character(),
         part = character(),
         interface = character(),
         parameter = character(),
         order = numeric(),
         setting = character())
}

#' Upload the static answer form definitions template.
#'
#' This template specifies how Shiny can render the answer form to a question for survey takers.
#'
#' It is designed for specifying answer forms with static data in the table. There are six columns:
#'
#' 1. form
#' 2. part
#' 3. interface
#' 4. parameter
#' 5. order
#' 6. setting
#'
#' From those names and the descriptions within this template, it can be reasoned that answer
#' forms define UI forms in survey takers can specify answers to questions. These forms can
#' contain multiple parts, which is useful for questions like "what is your name" which
#' often ellicit to two pieces of information: first name, middle name, and last name.
#'
#' @seealso \code{\link{upload_answer_form_loaders_header}} which handles dynamically
#'   specified answers to question.
#' @param project Character(1) tidy project.
#' @family Survey template uploaders
#' @export
upload_answer_forms_header = function(project = tidy_project) {
  skel = answer_forms_skeleton()
  survey_templates_upload_helper(project, path = "answer/forms", skeleton = skel,
                                 description =
                                   c("Name of answer form to be reused as applicable.",
                                     "Part name for where the respondent provides an answer.",
                                     "Shiny function which renders the interface as HTML.",
                                     "Argument name to the shiny function which renders HTML.",
                                     "Numeric ordering of supplied settings to parameters.",
                                     "Supplied settings to configure the interface."))
}

survey_events_skeleton = function() {
  tibble(event = character(),
         description = character())
}

#' Upload the survey events definitions template.
#'
#' 1. event
#' 2. description
#'
#' This table helps clarify what the events actually refer to in reality through their
#' given verbal descriptions.
#'
#' These events may be used throughout the survey.
#'
#' @seealso \code{\link{upload_subject_types_header}} which describes types of subjects.
#' @family Survey template uploaders
#' @param project Character(1) tidy project.
#' @export
upload_survey_events_header = function(project = tidy_project) {
  skel = survey_events_skeleton()
  survey_templates_upload_helper(project, path = "events", skeleton = skel,
                                 description =
                                   c("Concise identifier for the event happening within a given situation.",
                                     "Exposition about the defining details of what constitutes the event."))
}

survey_studies_skeleton = function() {
  tibble(study = character(),
         description = character())
}

#' Upload the Study definitions template.
#'
#' 1. study
#' 2. description
#'
#' This table limits is application to defining which studies were done and what they
#' tried to accomplish.
#'
#' @param project Character(1) tidy project.
#' @family Survey template uploaders
#' @export
upload_studies_header = function(project = tidy_project) {
  skel = survey_studies_skeleton()
  survey_templates_upload_helper(project, path = "studies", skeleton = skel,
                                 description = c("Unique identifier for study within survey.",
                                                 "Description of the study."))
}

studied_subjects_skeleton = function() {
  tibble(study = character(),
         type = character(),
         subject = character())
}

#' Upload the studied subjects template.
#'
#' This table enumerates the specific subjects studied and associates them with their type.
#'
#' 1. study
#' 2. type
#' 3. subject
#'
#' Since subjects might be subjected to multiple situations and events in which their relevant
#' aspects are subject to measurement, those  pieces of information are not included here because
#' doing so would compromise the generality of this disciplined form of thinking about data.
#' @param project Character(1) tidy project.
#' @family Survey template uploaders
#' @export
upload_studied_subjects_header = function(project = tidy_project) {
  skel = studied_subjects_skeleton()
  survey_templates_upload_helper(project, path = "studied/subjects", skeleton = skel,
                                 description = c("Study name which assigns subjects to situations.",
                                                 "Name of the population comparable subjects are drawn from.",
                                                 "Name which uniquely identifies the subject."))
}

studied_situations_skeleton = function() {
  tibble(study = character(),
         type = character(),
         situation = character())
}

#' Upload the studied situations template.
#'
#' 1. study
#' 2. type
#' 3. situation
#'
#' This table limits its application to defining which studies investigate which situations with
#' which types of subjects.
#' @family Survey template uploaders
#' @param project Character(1) tidy project.
#' @export
upload_studied_situations_header = function(project = tidy_project) {
  # TODO:
  # Think through why this template is the way it is. Why is type in there at all?

  # TODO:
  # This template seems to leave a big gap in not defining which aspects are studied in which situations.
  #
  # As it stands, all aspects are studied in all situations.
  #
  # This doesn't make sense for when you want to investigate general properties of subjects sharing a type or even just an aspect.
  #
  # Maybe the situation is generally, but then how to filter the questions so that questions of an
  # aspect are not repeated? What did that last sentence say?
  skel = studied_situations_skeleton()
  survey_templates_upload_helper(project,
                                 path = "studied/situations",
                                 skeleton = skel,
                                 description = c("Study name which assigns subjects to situations.",
                                                 "Name of the population comparable subjects are drawn from.",
                                                 "Name for describing the situation which the subject is exposed to."))
}


questions_skeleton = function() {
  tibble(question = character(),
         aspect = character(),
         form = character(),
         phrasing = character())
}

#' Upload the questions bank template.
#'
#' This table holds all the questions which can be asked for the entire survey. The assumption
#' being that only the subjects and situations change, but the questions of interest are reusable.
#'
#' There are four columns in this template:
#'
#' 1. question
#' 2. aspect
#' 3. form
#' 4. phrasing
#'
#' This table limits is application to defining what the questions are called, how they are presented
#' to respondents, and how their potential answers are chosen by them.
#'
#' Questions are tied to the aspects, with their phrasing specified in the fourth column, and the
#' potentially inputted answers specified according to the answer form symbols indicated by the
#' third column.
#' @family Survey template uploaders
#' @param project Character(1) tidy project.
#' @export
upload_questions_header = function(project = tidy_project) {
  skel = questions_skeleton()
  survey_templates_upload_helper(project, path = "questions", skeleton = skel,
                                 description = c("Unique name for a question asked about an aspect a subject.",
                                                 "Unique name for that aspect of a subject.",
                                                 "Unique name for the user interface shown to the respondent to submit an answer.",
                                                 "Exact phrasing of the question shown to the respondent."))
}

studies_skeleton = function() {
  tibble(study = character(),
         description = character())
}

#' Upload the study definitions template.
#'
#' 1. study
#' 2. description
#'
#' This table limits is application to defining which studies were done and a brief note
#' about what they tried to accomplish that helps the researcher map these studies back
#' to reality.
#'
#' @param project Character(1) tidy project.
#' @family Survey template uploaders
#' @export
upload_studies_header = function(project = tidy_project) {
  skel = studies_skeleton()
  survey_templates_upload_helper(project, path = "studies", skeleton = skel,
                                 description = c("Unique identifier for study within survey.",
                                                 "Description of the study."))
}

studied_events_skeleton = function() {
  tibble(study = character(),
         event = character())
}

#' Upload the Studied events definitions template.
#'
#' 1. study
#' 2. event
#'
#' This table limits its application to defining which events are applied to subjects
#' in which study. Sometimes there are differences between studies and sometimes a study
#' will be particularly interested in looking at those differences directly.
#'
#' @param project Character(1) tidy project.
#' @family Survey template uploaders
#' @export
upload_studied_events_header = function(project = tidy_project) {
  # TODO:
  # The phrasing "performed to observe the subject" worries me. I would think that "event" and
  # "situation" describe something like a "treatment".
  skel = studied_events_skeleton()
  survey_templates_upload_helper(project, path = "studied/events", skeleton = skel,
                                 description =
                                   c("Study name which assigns subjects to situations.",
                                     "Name for an event which is performed to observe the subject."))
}

subject_events_skeleton = function() {
  tibble(event = character(),
         aspect = character(),
         question = character())
}

#' Subject events definitions.
#'
#' 1. event
#' 2. aspect
#' 3. question
#'
#' This table defines what the events are and what questions they can answer about
#' what aspects of a subject. It does not concern itself with the particulars of any
#' specific event, but provides a summary of what could have been recorded.
#'
#' @param project Character(1) tidy project.
#' @export
upload_subject_events_header = function(project = tidy_project) {
  # TODO:
  # I'm confused by this partitioning. The documentation needs to be more clear.
  #
  # - How are events related to subjects and yet not to situations?
  #   - My reading is that events and aspects define scopes in which questions make sense.
  #     - Aspects applying to subjects (as specified by their types) and events applying to situations.
  # - Aren't aspects linked with types of subjects?
  # - Why is this talking about subjects and yet there is no "type" column?
  #   - My reading is that the notion of an Entity Component framework suggests thinking of types as
  #     just bags of aspects. The goal is to avoid having to resolve unnecessary hierarchical complexities
  #     which are irrelevant to the present study.
  skel = subject_events_skeleton()

  survey_templates_upload_helper(project, path = "subject/events", skeleton = skel,
                                 description =
                                   c("Name for an event which is performed to observe the subject.",
                                     "Name which uniquely identifies an aspect by which a subject may be profiled.",
                                     "Name for a question which helps characterize that aspect."))
}

survey_aspects_skeleton = function() {
  tibble(aspect = character(),
         description = character())
}

#' Survey aspects definitions.
#'
#' 1. aspect
#' 2. description
#'
#' In this discipline, an aspect refers to some interesting feature possessing some measurable
#' properties.
#' @param project Character(1) tidy project.
#' @export
upload_survey_aspects_header = function(project = tidy_project) {
  # TODO:
  # If this is also about subjects, then why doesn't it exist with respect to the subject subfolder?
  # - My reading of it is that multiple kinds of subjects can share an aspect. Both tables and donkeys
  #   have a shape for instance. That shape might be measured by height.
  # - My reading is that a question defines a measurable property related to that aspect.
  #
  # TODO:
  # If my reading about aspects is right, then the description might be wrong. Consider my example about
  # shapes.
  skel = survey_aspects_skeleton()
  survey_templates_upload_helper(project, path = "aspects", skeleton = skel,
                                 description =
                                   c("A particular aspect of that type of subject the question pertains to.",
                                     "Description of what the aspect represents about that type of subject."))
}

studied_aspects_skeleton = function() {
  tibble(study = character(),
         situation = character(),
         aspect = character())
}

#' Upload the studied aspects definitions template.
#'
#' This template has three columns:
#'
#' 1. study
#' 2. situation
#' 3. aspect
#'
#' This table defines what aspects are of interest within a particular study in a particular situation. It
#' does not concern itself with what types of things have those aspects. See the \code{\link{studied_subjects}}
#' function which returns a table giving the particular subjects and their types which are of interest to the study.
#' By combining these two tables along with the table produced by the \code{\link{studied_situations}}
#' function and the tables produced by the \code{\link{studied_aspects}} and \code{\link{studied_events}}
#' functions we can further contextualize which subjects are placed into what situations and which
#' aspects are of interest and which monitoring events are used to observe those aspects.
#'
#' @param project Character(1) tidy project.
#' @family Survey template uploaders
#' @export
upload_studied_aspects_header = function(project = tidy_project) {
  # TODO:
  # My take on this template is that not all aspects are relevant in all studies undertaken by the survey.
  # TODO:
  # In the documentation for the situation, it suggests that situations can mean different things depending on
  # the study. If this is the case, it should be documented.
  skel = studied_aspects_skeleton()
  survey_templates_upload_helper(project,
                                 path = "studied/aspects",
                                 skeleton = skel,
                                 description =
                                   c("Study name which assigns subjects to situations.",
                                     "Situation whose name is defined by the study.",
                                     "Name which uniquely identifies an aspect by which a subject may be profiled."))

}

interesting_aspects_skeleton = function() {
  tibble(type = character(),
         aspect = character())
}

#' Upload the template powering the \code{\link{interesting_aspects}} function.
#'
#' Interesting aspects include all aspects in this survey in the context of the type of
#' subject which includes those aspects.
#'
#' Thus this table simply has only two columns:
#'
#' 1. type
#' 2. aspect
#'
#' While certain studies in a survey might be interested in answering just a subset of the
#' questions characterizing the aspects of something (and other somethings like it), this table
#' documents all such aspects which define that type of subject, and by consequence define
#' the questions which characterize those aspects that may be intelligibly asked.
#'
#' This table should not be confused with \code{\link{survey_aspects}} which limits
#' its application to defining what the aspects actually are, with a verbal description. In other
#' words, this table focuses on associating a symbol representing the aspects which got defined
#' more descriptively in that other table.
#'
#' This table should also not be confused with \code{\link{study_aspects}} which
#' limits its application to defining which studies within a survey that are interested
#' in which aspects. Aspects by themselves can apply to many types of subjects. For example,
#' if we are interested in multiple types of subjects, we might be interested in comparing these
#' types with respect to those shared aspects. One potential conclusion being that wheras both
#' Donkeys and tables have an aspect of shape characterized to some extent by their height. Data
#' recorded show that on average Donkey's are taller than tables are.
#'
#' @param project Character(1) project name.
#' @importFrom tidyfs tidy_copy_header_to set_tidy_project
#' @importFrom tibble tibble
#' @family Survey template uploaders
#' @export
upload_subject_aspects_header = function(project = tidy_project()) {
  # TODO:
  # How does the documentation follow? It seems like the first few lines include a non-sequitor.
  # TODO:
  # The fact that there are three related "aspects" templates should give you pause. It makes
  # sense that there should be atleast two: one which defines the aspects and one which narrows
  # down which aspects are applicable within which study. So why this interesting aspects table?
  # Are we not to be interested in comparing the heights of donkeys and tables?
  skel = interesting_aspects_skeleton()
  survey_templates_upload_helper(project,
                                 path = "subject/aspects",
                                 skeleton = skel,
                                 description =
                                   c("Name of the population comparable subjects are drawn from.",
                                     "Name which uniquely identifies an aspect by which a subject may be profiled."))
}

answer_form_loader_skeleton = function() {
  tibble(form = character(),
         part = character(),
         interface = character(),
         parameter = character(),
         loader = character())
}

#' Upload the header powering the \code{\link{answer_form_loader}} function.
#'
#' Answer forms tell Shiny how to display choices to survey takers. However, they original
#' version only allowed static data to be rendered in the form.
#'
#' This template has five columns:
#'
#' 1. form
#' 2. part
#' 3. interface
#' 4. parameter
#' 5. loader
#'
#' The loader must be a function accessible from the running R session. It may be in another package
#' for example.
#'
#' @param project Character(1) project name.
#' @importFrom tidyfs tidy_copy_header_to
#' @importFrom tibble tibble
#' @importFrom magrittr %>%
#' @family Survey template uploaders
#' @export
upload_answer_form_loader_header = function(project = tidy_project()) {
  # TODO:
  # The documentation is not complete.
  # TODO:
  # There is a discrepancy between what the documentation says and what the table is.
  # I'm thinking that loader is more general.
  # - My initial reading on this is that its a bit different. I thought loaders were
  #   trying to enable questions to include options which do not have to be hard coded,
  #   but could instead by loaded from a function. In this way, the questions could be
  #   more dynamic, potentially even responding to answers given to other earlier questions
  #   within the same survey.
  skel  = answer_form_loader_skeleton()
  make_template_header(skel,
                       desc = c("Unique name of answer form in survey.",
                                "Unique identidy for addressing a part of a survey.",
                                "Shiny function which generates the HTML of the interface.",
                                "Parameter name to shiny function.",
                                "Function which returns the data that parameter expects.")) %>%
    tidy_copy_header_to(path = file.path("shiny/survey/form/loaders"),
                        overwrite = TRUE)
}

subject_framing_skeleton = function() {
  tibble(type = character(),
         framing = character())
}

#' Upload the header powering the \code{\link{subject_framings}} function.
#'
#' A subject framings table holds "template strings" (i.e. sentences with fill in the blank)
#' for referring to different types of subjects differently.
#'
#' So again, the table is quite simple having only two variables:
#'
#' 1. type
#' 2. framing
#'
#' For example, you might want to say "his" or "her" or "their" depending on the preferred
#' pronoun of that subject, the sub-groupings of which might reasonably constitute different
#' types.
#'
#' This framing is included near each question's phrasing at the top of the page.
#' @param project Character(1) project name.
#' @importFrom tidyfs tidy_copy_header_to
#' @importFrom tibble tibble
#' @family Survey template uploaders
#' @export
upload_subject_framing_header = function(project = tidy_project()) {
  skel = subject_framing_skeleton()
  survey_templates_upload_helper(project, path = "subject/framings", skel,
                                 description =
                                   c("Name of the population comparable subjects are drawn from.",
                                  "The phrasing by which a question is directed to a subject."))
}

answer_form_render_skeleton = function() {
  tibble(form = character(),
         part = character(),
         interface = character(),
         input = character(),
         output = character())
}

#' Experimental uploader for a template to provide alternative renderers for displaying forms.
#'
#' 1. form
#' 2. part
#' 3. interface
#' 4. input
#' 5. output
#'
#' @param project Character(1) project name.
#' @family Survey template uploaders
#' @seealso \code{\link{upload_answer_form_loader_header}} and \code{\link{upload_answer_forms_header}}.
#' @importFrom tidyfs tidy_copy_header_to
#' @importFrom tibble tibble
#' @export
upload_answer_form_render_header = function(project = tidy_project()) {
  # TODO:
  # Since there are two other uploaders which appear related to this one, please provide
  # some contextual description in the documentation to distinguish them.
  old = set_tidy_project(project)
  on.exit(set_tidy_project(old))
 answer_form_render_skeleton() %>%
    make_template_header(desc = c("Unique name of answer form in survey.",
                                  "Unique identify for addressing a part of a survey.",
                                  "Shiny function which generates the HTML of the interface.",
                                  "Shiny function which renders the output to HTML.",
                                  "Shiny function which displays the rendered output from rendered HTML.")) %>%
    tidy_copy_header_to(path = "shiny/survey/form/renders", # TODO: not answer/form/renders?
                        overwrite = TRUE)
}

answer_submissions_skeleton = function() {
  tibble(submitted = integer(),
         respondent = character(),
         study = character(),
         aspect = character(),
         phrasing = character(),
         type = character(),
         event = character(),
         situation = character(),
         subject = character(),
         question = character(),
         part = character(),
         order = integer(),
         answer = character())
}

#' Upload the header powering the \code{\link{survey_answer_submissions}} function.
#'
#' Answer submissions holds the variables which define a respondent's answer submission. This
#' means that it expands on the relevant bits of the table created from \code{\link{survey_questions}}.
#'
#' Trying to capture a whole lot of context in one table means this is particularly big, having
#' 13 columns:
#'
#' 1. submitted
#' 2. respondent
#' 3. study
#' 4. aspect
#' 5. phrasing
#' 6. type
#' 7. event
#' 8. situation
#' 9. subject
#' 10. question
#' 11. part
#' 12. order
#' 13. answer
#'
#' @family Survey template uploaders
#' @param project Character(1) tidy project name.
upload_answer_submissions_header = function(project = tidy_project()) {
  # TODO:
  # Why is this uploader not exported like the others?
  # TODO:
  # Incomplete documentation. In particular, what is "part"? How does it relate to "order"?
  # TODO:
  # I don't like that this doesn't include a column for the answer form shown.
  # It might be that the same question might be answered a different way when
  # presented with a different form.
  old = set_tidy_project(project)
  on.exit(set_tidy_project(old))
  answer_submissions_skeleton() %>%
    make_template_header(desc = c(submitted = "UNIX integer date time.",
                                  respondent = "Username of respondent who submitted an answer.",
                                  study = "Name of the study.",
                                  subject = "Unique identifier for the object subjected to a more or less controlled situation.",
                                  situation = "Unique identifier for the controlled situation.",
                                  event = "Unique identifer for the measurement event.",
                                  aspect = "Unique identifier for the particular aspect of the subject which is being profiled.",
                                  question = "Unique identifier for the particular question being asked.",
                                  part = "Unique identifier for the part of the question being answered.",
                                  order = "Ordering of the answered values within that part of the answer.",
                                  answer = "Unique identifier for the answer from the respondent for the question.")) %>%
    tidy_copy_header_to(path = "shiny/survey/answer/submissions",
                        overwrite = TRUE)
}

#' Upload the prioritization table header.
#'
#' The prioritization table provides a one-stop shop for defining survey priorities. In other words,
#' the order in which the questions are to be answered in order to maximize the amount of useful
#' information collected for the same amount of expended effort.
#'
#'
#' Study:
#'
#'   Either the study name or (ideally) the name "global" when category is study. It practice, I think
#'   this case will just ignore this column.
#'
#' Category:
#'
#'   The type of thing which you can prioritize. It can be one of:
#'
#'   'study' or 'subject' or 'question' or 'event' or 'aspect' or 'type' or 'situation'
#'
#' Domain:
#'
#'   The levels of the category to be explicitly prioritized.
#'
#' Priority:
#'
#'   Some numeric scheme for prioritizing the domain within the category.
#'
#' 1. study
#' 2. category
#' 3. domain
#' 4. priority
#'
#' @param survey Character(1).
#' @param project Character(1).
#' @family Survey template uploaders
upload_study_prioritization_header = function(project = tidy_project()) {
  # TODO:
  # Why is this function not exported either?
  old = set_tidy_project(project)
  on.exit(set_tidy_project(old))
  tibble(order = 1:4,
         name = c("study", "category", "domain", "priority"),
         input = c("character", "character", "character", "numeric"),
         model = c("character", "character", "character", "numeric"),
         description = c("Either the study name or the word global when the category is study.",
                         "Contextual category which can be prioritized including context as well as subjects and studies.",
                         "A level of the associated category.",
                         "Quantitative prioritization of the importance of the domain within the category.")) %>%
    tidy_copy_header_to(path = "shiny/survey/studied/priorities",
                        overwrite = TRUE)
}

#' Master uploader for tidyq2 templates.
#'
#' @param project Character(1).
#' @return Nothing.
#' @export
upload_tidyq2_templates = function(project = tidy_project()) {
  suppressWarnings({
    upload_answer_forms_header(project)
    upload_answer_form_loader_header(project)
    upload_answer_form_render_header(project) # TODO: experimental
    upload_answer_submissions_header(project)
    upload_studied_aspects_header(project)
    upload_survey_aspects_header(project)
    upload_subject_aspects_header(project)
    upload_survey_events_header(project)
    upload_subject_events_header(project)
    upload_studied_events_header(project)
    upload_studied_situations_header(project)
    upload_studies_header(project)
    upload_questions_header(project)
    upload_studied_subjects_header(project)
    upload_subject_types_header(project)
    upload_subject_framing_header(project)
    upload_study_prioritization_header(project)
  })
  message("Templates uploaded.")
}

#' Test whether the survey tables match the uploaded templates.
#' @return Logical(1).
are_survey_tables_consistent = function() {

}

#' Test whether the survey tables match the table skeletons.
#' @return Logical(1).
are_survey_tables_current = function() {

}

#' Define the conceptual framework for productively organizing experimental data.
#' @importFrom tibble tribble
#' @return Data Frame.
#' @export
tidyq2_conceptual_framework = function() {
  tribble(
    ~ concept,   ~ description,
    "survey",    "a scientific campaign in which one or more studies are conducted",
    "study",     "a set of experiments conducted for the purpose of making comparisons",
    "aspect",    "general property shared by all subjects being compared",
    "question",  "specific characteristic which helps define an aspect",
    "subject",   "an object exposed to a measurable event in a known (and ideally controlled) situation",
    "type",      "a group of subjects who all possess the same set of relevant aspects",
    "situation", "the state of the world surrounding the subject",
    "event",     "a process which is possible within the situation")
}

#' This function should render a plot of all the relationships
#' between concepts in the tidyq2 conceptual framework.
tidyq2_conceptual_graph = function() {

}
