library(devtools)
load_all()

library(dplyr)
library(stringr)
library(tidyfs)
library(tidyr)
set_project("demo")

# Generate the multi-graph of relationships between locations
edge_list =
tidyfs::find_tables(owner = user(), tbl_loc = "shiny/survey") %>%
  tibble(path = .) %>%
  filter(str_detect(path, "grail"),
         !str_detect(path, "template"),
         !str_detect(path, "session")) %>%
  mutate(header = lapply(path, \(x) readLines(x, n = 1L))) %>%
  tidyr::unnest_auto(header) %>%
  mutate(location = path %>% str_extract("grail/[^.]*") %>% str_sub(start = 7)) %>%
  select(-path) %>%
  separate_longer_delim(cols = "header", delim = ",") %>%
  select(location, header) %>%
  as.matrix()

demo_el = edge_list %>%
  as_tibble() %>%
  arrange(header)

blah = edge_list %>%
  igraph::graph_from_edgelist(directed = FALSE) %>%
  igraph::set_vertex_attr(name = "type", value = igraph::V(.)$name %in% edge_list[,1])

column_color = "darkblue"
table_color = "red3"

sequential_order = function(x) {
  z = as.integer(x) == 0L
  w = which(z)
  i = seq_along(w)
  v = which(!z)
  j = seq_along(v) + length(w)
  z[w] <- i
  z[v] <- j
  z
}

# Bipartite layout
plot(blah,
     vertex.shape = "none",
     vertex.label.color = ifelse(igraph::V(blah)$type, table_color, column_color),
     layout = igraph::layout_as_bipartite(blah)[,2:1],
     vertex.label.rotate = -pi/2)

# Columns
blah %>%
  igraph::bipartite_projection() %>%
  .$proj1 %>%
  plot(vertex.shape = "none",
       vertex.label.color = column_color,
       layout = igraph::layout_nicely(.))

# Tables
blah %>%
  igraph::bipartite_projection() %>%
  .$proj2 %>%
  plot(vertex.shape = "none",
       vertex.label.color = table_color,
       layout = igraph::layout_nicely(.))


