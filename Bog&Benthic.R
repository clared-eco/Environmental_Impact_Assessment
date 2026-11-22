#creating graphs and results for bog & benthic inverts

library(tidyverse)
library(readxl)

#loading data
setwd("~/Desktop/Environmental_Impact_Assessment")
bog <- file.choose("bog.xlsx")
file.exists(bog)

#filtering the habitat types
get_habitat <- function(id) {
  case_when(str_starts(id, "SS-INV-PD-") ~ "Bog",
            str_starts(id, "SS-INV-KS-") ~ "South stream",
            str_starts(id, "NS-INV-KS-") ~ "North stream") |>
    factor(levels = c("Bog", "South stream", "North stream"))
}

#assigning colors to locations
hab_cols <- c("Bog" = "lightgreen", "North stream" = "lightblue")

#defining events to make easier for graph creation
events <- read_excel(bog, sheet = "Sampling Events") |>
  filter(str_detect(eventID, "-INV-")) |>
  transmute(eventID, habitat = get_habitat(eventID))

#filtering occurences just for inverts, making 
inv <- read_excel(bog, sheet = "Associated Occurrences",
                  range = "A2:P16", col_names = FALSE) |>
  select(eventID = 1, commonName = 7, count = 13, status = 16) |>
  fill(eventID) |>
  filter(status == "present") |>
  mutate(group = commonName,
         habitat = get_habitat(eventID))

#sample by taxon counts, making invert data long
inv_long <- inv |>
  count(eventID, group, wt = count, name = "n") |>
  complete(eventID = events$eventID, group, fill = list(n = 0)) |>
  filter(!is.na(group)) |>
  mutate(habitat = get_habitat(eventID))

#creating total abundance by taxon graph
inv |>
  count(group, wt = count, name = "total") |>
  ggplot(aes(total, fct_reorder(group, total))) +
  geom_col(fill = "lightblue") +
  geom_text(aes(label = total), hjust = -0.2, size = 3.5) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(x = "Total Individuals", y = NULL,
       title = "Invertebrate Abundance by Taxon in Bog and Streams") +
  theme_minimal(base_size = 12)


#Graph 1: total abundance by taxon and location
inv |>
  count(group, habitat, wt = count, name = "total") |>
  ggplot(aes(total, fct_reorder(group, total, .fun = sum), fill = habitat)) +
  geom_col() +
  scale_fill_manual(values = hab_cols, drop = FALSE) +
  labs(x = "Total Individuals", y = NULL, fill = "Habitat",
       title = "Invertebrate Abundance by Taxon and Habitat") +
  theme_minimal(base_size = 12)

#Graph 2: taxon by sample heatmap, grouped by habitat
ggplot(inv_long, aes(eventID, group, fill = n)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = ifelse(n > 0, n, "")), size = 3.5) +
  facet_grid(. ~ habitat, scales = "free_x", space = "free_x") +
  scale_fill_gradient(low = "grey95", high = "darkblue") +
  labs(x = NULL, y = NULL, fill = "Individuals",
       title = "Invertebrate Occurrence by Sample") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank())

#Graph 3: Richness and abundance per sample by habitat
inv_long |>
  group_by(eventID, habitat) |>
  summarise(Abundance = sum(n),
            `Taxon richness` = sum(n > 0), .groups = "drop") |>
  pivot_longer(c(Abundance, `Taxon richness`), names_to = "metric") |>
  ggplot(aes(eventID, value, fill = habitat)) +
  geom_col() +
  facet_wrap(~ metric, scales = "free_y") +
  scale_fill_manual(values = hab_cols, drop = FALSE) +
  labs(x = NULL, y = NULL, fill = "Habitat",
       title = "Abundance and Taxon Richness per Sample") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#Vegetation Graphs

#assigning bog indicators
bog_indicators <- c("Sphagnum Moss", "Round-leaved sundew", "Bog Asphodel",
                    "Common cottongrass", "Cross leave heather", "Bog Myrtle",
                    "Marsh St. John’s Wort", "Heather") 

#preparing rest of veg bog data for graph making
veg <- read_excel(bog, sheet = "Associated Occurrences",
                 range = "A19:J56", col_names = FALSE) |>
  select(quadrat = 1, species = 7, dafor = 8) |>
  fill(quadrat) |>
  mutate(
    dafor = factor(dafor, levels = c("Rare", "Occasional", "Frequent", "Abundant", "Dominant")),
    category = case_when(
      species == "Rhododendron"      ~ "Invasive non-native",
      species %in% bog_indicators    ~ "Bog indicator",
      TRUE                           ~ "Other"),
    category = factor(category, levels = c("Invasive non-native", "Bog indicator", "Other"))
  )

cat_cols <- c("Invasive non-native" = "coral",
              "Bog indicator"       = "lightgreen",
              "Other"               = "grey")

nq <- n_distinct(veg$quadrat)   

#Graph 4: % of quadrats each species appeared in
veg |>
  group_by(species, category) |>
  summarise(pct = n_distinct(quadrat) / nq * 100, .groups = "drop") |>
  ggplot(aes(pct, fct_reorder(species, pct), fill = category)) +
  geom_col() +
  scale_fill_manual(values = cat_cols) +
  labs(x = paste0("% of ", nq, " quadrats"), y = NULL, fill = NULL,
       title = "Frequency of Occurrence") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

#Graph 5: DAFOR heatmap
ggplot(veg, aes(quadrat, species, fill = dafor)) +
  geom_tile(colour = "white") +
  facet_grid(category ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_fill_brewer(palette = "YlGn", drop = TRUE, na.value = "grey95") +
  labs(x = NULL, y = NULL, fill = "DAFOR",
       title = "DAFOR Abundance by Quadrat",
       caption = "Zero 'Abundant' Recorded") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text.y.left = element_text(angle = 0, face = "bold", hjust = 1),
        strip.placement = "outside",
        panel.grid = element_blank())

#Graph 6: species composition per quadrat by category
veg |>
  count(quadrat, category) |>
  complete(quadrat, category, fill = list(n = 0)) |>
  ggplot(aes(quadrat, n, fill = category)) +
  geom_col() +
  scale_fill_manual(values = cat_cols) +
  labs(x = NULL, y = "Number of Species", fill = NULL,
       title = "Vegetation Composition by Quadrat") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")

