
##=============================================================================
##
## Marius O. Johansen, 2026
##
## This code was written in  RStudio 2022.07.1+554 "Spotted Wakerobin"
## release. Functions and package compatibility may be subject to
## change. 
##
##=============================================================================

## Libraries
pkgs <- c(
  "readxl", "dplyr", "ggplot2", "viridis", "tidyr", "nnet", "forcats", 
  "ggeffects", "scales", "viridis", "forcats", "patchwork"
  )
for (p in pkgs) {
  if (!require(p, character.only = TRUE)) {
    install.packages(p)
    library(p, character.only = TRUE)
    }
  }
df <- read_excel("Data.xlsx", col_names = TRUE)
df_clean <- df %>%
  filter(!is.na(Where))
df_summary <- df %>%
  group_by(Year, Where) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(Year) %>%
  mutate(prop = n / sum(n))

##=============================================================================
##
## PLOT 1
##
##=============================================================================

df_clean <- df %>%
  filter(!is.na(Where), Where != "") %>%
  mutate(
    Where_simple = case_when(
      Where == "Student" ~ "Student",
      Where == "Teacher" ~ "Teacher",
      Where == "Preschool" ~ "Preschool",
      TRUE ~ "Other"
      )
    )

p1 <- ggplot(df_clean, aes(x = Year, fill = Where_simple)) +
  #geom_density(alpha = 0.2, adjust = 1.2) +
  #geom_density(alpha = 0.3, position = "identity") +
  geom_density(aes(weight = 1), alpha = 0.3) +
  scale_fill_viridis_d(option = "C", begin = 0.2, end = 0.8) +
  labs(
    x = "Year of submission",
    y = "Density",
    fill = "Background",
    title = "Distribution of student backgrounds over time"
    ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "grey85"),
    legend.position = "top",
    plot.title = element_text(face = "bold", size = 15)
    )

##=============================================================================
##
## PLOT 2
##
##=============================================================================

df <- read_excel("Data.xlsx", col_names = TRUE)
df_clean <- df %>%
  filter(!is.na(Where), Where != "") %>%
  mutate(
    Where_simple = case_when(
      Where == "Student" ~ "Student",
      Where == "Teacher" ~ "Teacher",
      Where == "Preschool" ~ "Preschool",
      TRUE ~ "Other"
      )
    )
df_summary <- df_clean %>%
  group_by(Year, Where_simple) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(Year) %>%
  mutate(prop = n / sum(n))

p2 <- ggplot(df_summary, aes(x = Year, y = prop, fill = Where_simple)) +
  geom_col(width = 0.7, color = "white", size = 0.2) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_x_continuous(breaks = seq(min(df_summary$Year),
                                  max(df_summary$Year),
                                  by = 1)) +
  scale_fill_viridis_d(option = "C", begin = 0.1, end = 0.9) +
  labs(
    x = "Year of submission",
    y = "Proportion of students",
    fill = "Background",
    title = "Student backgrounds over time"
    ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "grey85"),
    axis.line.x = element_line(color = "black"),
    legend.position = "top",
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10),
    plot.title = element_text(face = "bold", size = 15)
    )

##=============================================================================
##
## PLOT 3
##
##=============================================================================

p3 <- ggplot(df_clean, aes(x = Year)) +
  geom_bar(fill = "#2C7BB6", width = 0.7) +  
  scale_x_continuous(breaks = seq(min(df_clean$Year),
                                  max(df_clean$Year),
                                  by = 1)) +
  labs(
    x = "Year of submission",
    y = "Number of students",
    title = "Available theses each year"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "grey85"),
    axis.line.x = element_line(color = "black"),
    plot.title = element_text(face = "bold", size = 15)
  )

p1 / p2 / p3

##=============================================================================
##
## END
##
##=============================================================================