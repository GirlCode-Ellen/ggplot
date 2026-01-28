
### Author: Ellen Tosolini                        
### Description: 


# Install required libraries
library(tidyverse)
library(ggalluvial)
library(ggplot2)
library(tidyr)
library(dplyr)
library(plyr)



make_paths_for_diag <- function(diag_name, freqs) {
  tibble(
    diagnosis = diag_name,
    path = c(
      "Survives all filters",
      "Eliminated at stage1",
      "Eliminated at stage2",
      "Eliminated at stage3",
      "Eliminated at stage4",
      "Eliminated at stage5",
      "Eliminated at stage6"),
    stage0 = "All results",
    stage1 = c("Last10yrs",      "Eliminated",      "Last10yrs",       "Last10yrs",     "Last10yrs",    "Last10yrs",     "Last10yrs"),
    stage2 = c("English",        "Eliminated",      "Eliminated",      "English",       "English",      "English",       "English" ),
    stage3 = c("Human",          "Eliminated",      "Eliminated",      "Eliminated",    "Human",        "Human",         "Human"  ),
    stage4 = c("Relevant",       "Eliminated",      "Eliminated",      "Eliminated",    "Eliminated",   "Relevant",      "Relevant"),
    stage5 = c("Open Access",    "Eliminated",      "Eliminated",      "Eliminated",    "Eliminated",   "Eliminated",    "Open Access"),
    stage6 = c("Labels",         "Eliminated",      "Eliminated",      "Eliminated",    "Eliminated",   "Eliminated",    "Eliminated"),
    freq = freqs)
}


# Frequencies for each diagnosis
freqs_autism <- c(3, 14, 0, 39, 46, 9, 3)
freqs_depression <- c(2, 7, 2, 89, 84, 10, 1)
freqs_bipolar <- c(1, 0, 0, 0, 4, 6, 0)
freqs_schiz <- c(1, 2, 0, 12, 9, 11, 1)

df_autism <- make_paths_for_diag("Autism", freqs_autism)
df_depression <- make_paths_for_diag("Depression", freqs_depression)
df_bipolar <- make_paths_for_diag("Bipolar", freqs_bipolar)
df_schiz <- make_paths_for_diag("Schizophrenia", freqs_schiz)

# Combine them
df_paths_all <- bind_rows(
  mutate(df_autism, path = paste0("Autism_", path)),
  mutate(df_depression, path = paste0("Depression_", path)),
  mutate(df_bipolar, path = paste0("Bipolar_", path)),
  mutate(df_schiz, path = paste0("Schiz_", path)))



## Pivot to long form
df_long_all <- df_paths_all %>%
  pivot_longer(cols = starts_with("stage"), names_to = "stage", values_to = "category") %>%
  mutate(stage_index = as.integer(gsub("[^0-9]", "", stage)),
         freq = ifelse(category == "Eliminated", 0, freq)) # Set frequency to 0 if eliminated



# Finally, plot with ggplot + ggalluvial:
ggplot(df_long_all,
       aes(x = stage,
           alluvium = path,
           stratum = category,
           y = freq,
           fill = diagnosis,
           order = as.integer(diagnosis))) +  # <-- trying to force the plot to keep diagnosis groups together
  geom_stratum(width = 0.2, colour = "grey") +
  geom_alluvium(width = 0.2, alpha = 0.8,
                lode.guidance = "forward",    # <-----
                aes.bind = "alluvia") +       # <-----
geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3) +
  scale_x_discrete(limits = c("stage0","stage1","stage2","stage3","stage4", "stage5", "stage6"),
                   labels = c("Original", "Last 10 yrs", "English", "Human data", "Relevant to Project", "Data Available", "Data Labels")) +
  labs(x = "Filter stage",
       y = "Number of articles",
       title = "Literature Search Filtering Process") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        legend.position = "bottom") + scale_y_sqrt() + theme(axis.text.y = element_blank())






