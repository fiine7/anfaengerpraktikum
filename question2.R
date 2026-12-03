

# Question 2:
# Which disorders frequently occur together, such as ADHD and learning disabilities?

child24 <- child24
library(ggplot2)
library(dplyr)
library(purrr)

disorder_data <- data.frame(
  "ever_adhd" = child24$ADHDEV_C,
  "currently_adhd" = child24$ADHDNW_C,
  "ever_int_disab" = child24$IDEV1_C,
  "currently_int_disab" = child24$IDNW1_C,
  "ever_autism" = child24$ASDEV_C,
  "currently_autism" = child24$ASDNW_C,
  "ever_dev_delay" = child24$DDEV_C,
  "currently_dev_delay" = child24$DDNW_C,
  "ever_learning_disab" = child24$LDEV_C,
  "currently_learning_disab" = child24$LDNW_C
)

disorder_data <- disorder_data %>% mutate(
  adhd = factor(ever_adhd,
                levels = c(1, 2),
                labels = c("ADHS", "Keine ADHS")
  ),
  learning_disability = factor(ever_learning_disab,
                               levels = c(1, 2),
                               labels = c("Lernbehinderung", "Keine Lernbehinderung")
  ),
  autism = factor(ever_autism,
                  levels = c(1, 2),
                  labels = c("Autismus", "Kein Autismus")
  ),
  intellectual_disability = factor(ever_int_disab,
                                   levels = c(1, 2),
                                   labels = c("Geistige Behinderung", "Keine geistige Behinderung")
  ),
  developmental_delay = factor(ever_dev_delay,
                               levels = c(1, 2),
                               labels = c("Entwicklungsverzögerung", "Keine Entwicklungsverzögerung")
  )
)

compare_conditions <- function(data, cond1, cond2, label) {
  data %>%
    filter(!is.na(.data[[cond1]]), !is.na(.data[[cond2]])) %>%
    group_by(.data[[cond1]], .data[[cond2]]) %>%
    summarize(n = n(), .groups = "drop") %>%
    group_by(.data[[cond1]]) %>%
    mutate(percentage = n / sum(n) * 100) %>%
    filter(.data[[cond2]] == label) %>%
    filter(.data[[cond1]] == levels(data[[cond1]])[1]) %>%
    rename(
      first_condition = all_of(cond1),
      second_condition = all_of(cond2)
    )
}

compare_adhd_and_ld <- disorder_data %>% compare_conditions("adhd",
                                                            "learning_disability",
                                                            "Lernbehinderung")

compare_adhd_and_autism <- disorder_data %>% compare_conditions("adhd",
                                                                "autism",
                                                                "Autismus")

compare_adhd_and_id <- disorder_data %>% compare_conditions("adhd",
                                                            "intellectual_disability",
                                                            "Geistige Behinderung")

compare_adhd_and_dd <- disorder_data %>% compare_conditions("adhd",
                                                            "developmental_delay",
                                                            "Entwicklungsverzögerung")

complete_adhd_comparisons <- compare_adhd_and_ld %>% bind_rows(compare_adhd_and_autism, compare_adhd_and_id, compare_adhd_and_dd)

compare_autism_and_ld <- disorder_data %>% compare_conditions("autism",
                                                              "learning_disability",
                                                              "Lernbehinderung")

compare_autism_and_adhd <- disorder_data %>% compare_conditions("autism",
                                                                "adhd",
                                                                "ADHS")

compare_autism_and_id <- disorder_data %>% compare_conditions("autism",
                                                              "intellectual_disability",
                                                              "Geistige Behinderung")

compare_autism_and_dd <- disorder_data %>% compare_conditions("autism",
                                                              "developmental_delay",
                                                              "Entwicklungsverzögerung")

complete_autism_comparisons <- compare_autism_and_ld %>% bind_rows(compare_autism_and_adhd,
                                                                   compare_autism_and_id,
                                                                   compare_autism_and_dd)


compare_ld_and_autism <- disorder_data %>% compare_conditions("learning_disability",
                                                              "autism",
                                                              "Autismus")

compare_ld_and_adhd <- disorder_data %>% compare_conditions("learning_disability",
                                                            "adhd",
                                                            "ADHS")

compare_ld_and_id <- disorder_data %>% compare_conditions("learning_disability",
                                                          "intellectual_disability",
                                                          "Geistige Behinderung")

compare_ld_and_dd <- disorder_data %>% compare_conditions("learning_disability",
                                                          "developmental_delay",
                                                          "Entwicklungsverzögerung")

complete_ld_comparisons <- compare_ld_and_autism %>% bind_rows(compare_ld_and_adhd,
                                                               compare_ld_and_id,
                                                               compare_ld_and_dd)


compare_dd_and_ld <- disorder_data %>% compare_conditions("developmental_delay",
                                                          "learning_disability",
                                                          "Lernbehinderung")

compare_dd_and_adhd <- disorder_data %>% compare_conditions("developmental_delay",
                                                            "adhd",
                                                            "ADHS")

compare_dd_and_id <- disorder_data %>% compare_conditions("developmental_delay",
                                                          "intellectual_disability",
                                                          "Geistige Behinderung")

compare_dd_and_autism <- disorder_data %>% compare_conditions("developmental_delay",
                                                              "autism",
                                                              "Autismus")

complete_dd_comparisons <- compare_dd_and_autism %>% bind_rows(compare_dd_and_id,
                                                               compare_dd_and_adhd,
                                                               compare_dd_and_ld)



compare_id_and_ld <- disorder_data %>% compare_conditions("intellectual_disability",
                                                          "learning_disability",
                                                          "Lernbehinderung")

compare_id_and_adhd <- disorder_data %>% compare_conditions("intellectual_disability",
                                                            "adhd",
                                                            "ADHS")

compare_id_and_dd <- disorder_data %>% compare_conditions("intellectual_disability",
                                                          "developmental_delay",
                                                          "Entwicklungsverzögerung")

compare_id_and_autism <- disorder_data %>% compare_conditions("intellectual_disability",
                                                              "autism",
                                                              "Autismus")

complete_id_comparisons <- compare_id_and_autism %>% bind_rows(compare_id_and_dd,
                                                               compare_id_and_adhd,
                                                               compare_id_and_ld)

all_comparisons <- complete_adhd_comparisons %>% bind_rows(complete_dd_comparisons,
                                                           complete_id_comparisons,
                                                           complete_autism_comparisons,
                                                           complete_ld_comparisons,
)

heatmap <- all_comparisons %>% ggplot(aes(x = first_condition, y = second_condition, fill = percentage)) +
  geom_tile(
    width = 0.9,
    height = 0.9,
    color = "white",
    linewidth = 0.5
  ) +
  scale_fill_gradient(
    low = "#FCE4EC",
    high = "#AD1457",
    name = "Anteil (%)"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 35, hjust = 1, size = 10, color = "black"),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title = element_blank(),
    plot.title = element_text(size = 13, hjust = 0.5, face = "bold",
                              margin = margin(b = 20)),
    plot.caption = element_text(size = 9, hjust = 0, color = "grey30",
                                margin = margin(t = 15)),
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    panel.grid = element_blank(),
    # panel.background = element_rect(fill = "grey90"),
    # panel.border = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    legend.position = "right"
  ) +
  labs(
    title = "Gemeinsames Auftreten verschiedener\nDiagnosen bei Kindern",
    x = "",
    y = ""
  ) +
  coord_fixed() +
  geom_text(mapping = aes(label = round(percentage)),
            size = 3.5,
            color = "black")


heatmap
