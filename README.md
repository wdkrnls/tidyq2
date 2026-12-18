# tidyq2

The goal of tidyq2 is to build on a grammar of experimentation to
facilitate prioritized surveys — "tidy quantitative questioning." It
helps define what is being studied (subjects, situations, events,
aspects), check the consistency of a study specification, prioritize
survey content, and build interactive answer-collection interfaces.

## Installation

You can install the development version of tidyq2 like so:

``` r
setwd("path/to/tidyq2")
devtools::install()
```

tidyq2 builds on [tidyfs](../tidyfs) for project and data management, so
that package must be available as well.

## Functionality

Key areas of the package:

- **Study specification** — `studied_subjects()`, `studied_situations()`,
  `studied_events()`, `studied_aspects()`, and related accessors describe
  what a study covers.
- **Consistency checks** — `study_consistency_check()`,
  `event_consistency_check()`, `situation_consistency_check()`,
  `aspect_consistency_check()` validate a study specification.
- **Prioritization** — `study_priorities()`, `applied_priority()`,
  `interesting_aspects()` help prioritize what to ask.
- **Surveys & interfaces** — `potential_surveys()`, `complete_surveys()`,
  `build_interface()`, `preview_answer_form()`, `edit_data()` generate and
  preview survey interfaces.

### Example

``` r
library(tidyq2)

# tidyq2 works against a tidyfs project; see ?set_tidy_researcher and the
# study-specification accessors to get started.
```

## Status

This package is provided as-is. We welcome issues and pull requests but
cannot guarantee response times.
