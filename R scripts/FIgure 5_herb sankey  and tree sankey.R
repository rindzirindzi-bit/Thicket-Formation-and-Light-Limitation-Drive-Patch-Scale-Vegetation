library(networkD3)
library(dplyr)
library(tidyr)
library(htmlwidgets)



#tree sankey plot is generated as a separate html file
#can assign species labels sep;arately
# Packages
library(dplyr)
library(networkD3)
library(htmlwidgets)

# Data
data <- data.frame(
  Species = c(
    "Hippobromus pauciflorus",
    "Canthium ciliatum",
    "Afrocanthium mundianum",
    "Brachylaena discolor",
    "Carissa macrocarpa",
    "Dovyalis rotundifolia",
    "Scolopia mundii",
    "Ehretia rigida",
    "Ziziphus mucronata",
    "Putterlickia pyracantha",
    "Vachellia karroo","Vachellia karroo","Vachellia karroo",
    "Scutia myrtina","Scutia myrtina","Scutia myrtina",
    "Gymnosporia buxifolia","Gymnosporia buxifolia","Gymnosporia buxifolia",
    "Olea europaea","Olea europaea",
    "Open grassland"
  ),
  Target = c(
    "E","E","E","E","E","E","E","E","E","E",  # to E
    "B","C","D",                                # V. karroo
    "C","D","E",                                # Scutia
    "C","D","E",                                # Gymnosporia
    "D","E",                                    # Olea
    "A"                                         # grassland
  ),
  Value = 1
)

# Nodes and links
nodes <- data.frame(name = unique(c(data$Species, data$Target)))

links <- data %>%
  mutate(
    source = match(Species, nodes$name) - 1,
    target = match(Target,  nodes$name) - 1
  ) %>%
  select(source, target, Value)

# Group assignment: targets keep their letter; species become "default"
nodes$group <- ifelse(nodes$name %in% c("A","B","C","D","E"),
                      nodes$name, "default")

# Link colors follow the TARGET node’s group
links$group <- sapply(links$target, function(i) nodes$group[i + 1])

# Optional: hide labels on nodes (keep if you want empty labels)
nodes_no_labels <- nodes
nodes_no_labels$name <- ""

# Color scale -> all valid CSS/hex values
# default = grey; A..E = green palette
colour_scale_js <- 'd3.scaleOrdinal()
  .domain(["default","A","B","C","D","E"])
  .range(["#B3B3B3","#C1FFC1","#98FB98","#7CCD7C","#228B22","#006400"])'

# Build Sankey
sankey <- sankeyNetwork(
  Links = links,
  Nodes = nodes_no_labels,   # use `nodes` if you want labels shown
  Source = "source",
  Target = "target",
  Value  = "Value",
  NodeID = "name",
  NodeGroup = "group",
  LinkGroup = "group",
  sinksRight = TRUE,
  nodeWidth = 30,
  fontSize = 14,
  nodePadding = 20,
  margin = list(left = 200, right = 200, top = 100, bottom = 100),
  colourScale = colour_scale_js
)

# Save
saveWidget(sankey, file = "vip.html", selfcontained = TRUE)




#The figure will be loaded into your workspace as an HTML file
#Label the nodes according to the list

# Packages
library(dplyr)
library(networkD3)
library(htmlwidgets)

# Data
data <- data.frame(
  Species = c(
    "Cymbopogon pospischilii",
    "Cyperus rotundus",
    "Setaria sphacelata",
    "Cymbopogon caesius", "Cymbopogon caesius",
    "Eragrostis chloromelas", "Eragrostis chloromelas", "Eragrostis chloromelas",
    "Hibiscus aethiopicus", "Hibiscus aethiopicus", "Hibiscus aethiopicus",
    "Eragrostis curvula", "Eragrostis curvula", "Eragrostis curvula",
    "Eragrostis plana", "Eragrostis plana", "Eragrostis plana",
    "Cynodon dactylon", "Cynodon dactylon", "Cynodon dactylon", "Cynodon dactylon",
    "Oxalis pes-caprae", "Oxalis pes-caprae", "Oxalis pes-caprae", "Oxalis pes-caprae",
    "Sporobolus fimbriatus", "Sporobolus fimbriatus", "Sporobolus fimbriatus", "Sporobolus fimbriatus",
    "Digitaria eriantha", "Digitaria eriantha", "Digitaria eriantha",
    "Sporobolus africanus", "Sporobolus africanus", "Sporobolus africanus",
    "Themeda triandra", "Themeda triandra", "Themeda triandra",
    "Pellea viridis", "Pellea viridis", "Pellea viridis",
    "Panicum maximum", "Panicum maximum", "Panicum maximum",
    "Loudetia flavida", "Loudetia flavida",
    "Cyperus spp."
  ),
  Target = c(
    "A",
    "A",
    "A",
    "A","B",
    "A","B","C",
    "A","B","C",
    "A","B","C",
    "A","B","C",
    "A","B","C","D",
    "A","B","C","D",
    "A","B","C","D",
    "A","B","D",
    "B","C","D",
    "B","C","D",
    "C","D","E",
    "B","D","E",
    "D","E",
    "E"
  ),
  Value = 1
)

# Nodes & links
nodes <- data.frame(name = unique(c(data$Species, data$Target)))
links <- data %>%
  mutate(
    source = match(Species, nodes$name) - 1,
    target = match(Target,  nodes$name) - 1
  ) %>%
  select(source, target, Value)

# Targets keep their letter; species become "default"
nodes$group <- ifelse(nodes$name %in% c("A","B","C","D","E"),
                      nodes$name, "default")

# Links take the TARGET group
links$group <- sapply(links$target, function(i) nodes$group[i + 1])

# (optional) hide node labels
nodes_no_labels <- nodes
nodes_no_labels$name <- ""


colour_scale_js <- 'd3.scaleOrdinal()
  .domain(["default","A","B","C","D","E"])
  .range(["#B3B3B3","#C1FFC1","#98FB98","#7CCD7C","#228B22","#006400"])'

# Sankey
sankey <- sankeyNetwork(
  Links = links,
  Nodes = nodes_no_labels,   # use `nodes` to show labels
  Source = "source",
  Target = "target",
  Value  = "Value",
  NodeID = "name",
  NodeGroup = "group",
  LinkGroup = "group",
  sinksRight = TRUE,
  nodeWidth = 30,
  fontSize = 14,
  nodePadding = 13,
  margin = list(left = 200, right = 200, top = 100, bottom = 100),
  colourScale = colour_scale_js
)

# Save
saveWidget(sankey, file = "doodoo2.html", selfcontained = TRUE)





