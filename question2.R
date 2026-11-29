# Question 2:
# Which disorders frequently occur together, such as ADHD and learning disabilities?

child24 <- child24
library(ggplot2)
library(dplyr)
library(purrr)

disorderData <- data.frame(
  "everADHD" = child24$ADHDEV_C,
  "currentlyADHD" = child24$ADHDNW_C,
  "everIntDisab" = child24$IDEV1_C,
  "currentlyIntDisab" = child24$IDNW1_C,
  "everAutism" = child24$ASDEV_C,
  "currentlyAutism" = child24$ASDNW_C,
  "everDevDelay" = child24$DDEV_C,
  "currentlyDevDelay" = child24$DDNW_C,
  "everLearningDisab" = child24$LDEV_C,
  "currentlyLearningDisab" = child24$LDNW_C
)

disorderData <- disorderData %>% mutate(
  ADHD = factor(everADHD,
                levels = c(1, 2),
                labels = c("ADHD", "No ADHD")
                ),
  LearningDisability = factor(everLearningDisab,
                         levels = c(1, 2),
                         labels = c("Learning Disability", "No Learning Disability")
                         ),
  Autism = factor(everAutism,
                  levels = c(1, 2),
                  labels = c("Autism", "No Autism")
                  ),
  IntellectualDisability = factor(everIntDisab,
                                  levels = c(1, 2),
                                  labels = c("Intellectual Disability", "No Intellectual Disability")
                                  ),
  DevelopmentalDelay = factor(everDevDelay,
                              levels = c(1, 2),
                              labels = c("Developmental Delay", "No Developmental Delay")
                              )
)

compareConditions <- function(data, cond1, cond2, label) {
  data %>%
    filter(!is.na(.data[[cond1]]), !is.na(.data[[cond2]])) %>%
    group_by(.data[[cond1]], .data[[cond2]]) %>%
    summarize(n = n(), .groups = "drop") %>%
    group_by(.data[[cond1]]) %>%
    mutate(percentage = n / sum(n) * 100) %>%
    filter(.data[[cond2]] == label) %>%
    filter(.data[[cond1]] == levels(data[[cond1]])[1]) %>%
    rename(
      FirstCondition = all_of(cond1),
      SecondCondition = all_of(cond2)
    )
}

compareADHDandLD <- disorderData %>% compareConditions("ADHD",
                                                       "LearningDisability",
                                                       "Learning Disability")

compareADHDandAutism <- disorderData %>% compareConditions("ADHD",
                                                           "Autism",
                                                           "Autism")

compareADHDandID <- disorderData %>% compareConditions("ADHD",
                                                       "IntellectualDisability",
                                                       "Intellectual Disability")

compareADHDandDD <- disorderData %>% compareConditions("ADHD",
                                                       "DevelopmentalDelay",
                                                       "Developmental Delay")

completeADHDComparisons <- compareADHDandLD %>% bind_rows(compareADHDandAutism, compareADHDandID, compareADHDandDD)

compareAutismandLD <- disorderData %>% compareConditions("Autism",
                                                       "LearningDisability",
                                                       "Learning Disability")

compareAutismandADHD <- disorderData %>% compareConditions("Autism",
                                                           "ADHD",
                                                           "ADHD")

compareAutismandID <- disorderData %>% compareConditions("Autism",
                                                       "IntellectualDisability",
                                                       "Intellectual Disability")

compareAutismandDD <- disorderData %>% compareConditions("Autism",
                                                       "DevelopmentalDelay",
                                                       "Developmental Delay")

completeAutismComparisons <- compareAutismandLD %>% bind_rows(compareAutismandADHD,
                                                              compareAutismandID,
                                                              compareAutismandDD)


compareLDandAutism <- disorderData %>% compareConditions("LearningDisability",
                                                         "Autism",
                                                         "Autism")

compareLDandADHD <- disorderData %>% compareConditions("LearningDisability",
                                                           "ADHD",
                                                           "ADHD")

compareLDandID <- disorderData %>% compareConditions("LearningDisability",
                                                         "IntellectualDisability",
                                                         "Intellectual Disability")

compareLDandDD <- disorderData %>% compareConditions("LearningDisability",
                                                         "DevelopmentalDelay",
                                                         "Developmental Delay")

completeLDComparisons <- compareLDandAutism %>% bind_rows(compareLDandADHD,
                                                              compareLDandID,
                                                              compareLDandDD)


compareDDandLD <- disorderData %>% compareConditions("DevelopmentalDelay",
                                                         "LearningDisability",
                                                         "Learning Disability")

compareDDandADHD <- disorderData %>% compareConditions("DevelopmentalDelay",
                                                           "ADHD",
                                                           "ADHD")

compareDDandID <- disorderData %>% compareConditions("DevelopmentalDelay",
                                                         "IntellectualDisability",
                                                         "Intellectual Disability")

compareDDandAutism <- disorderData %>% compareConditions("DevelopmentalDelay",
                                                         "Autism",
                                                         "Autism")

completeDDComparisons <- compareDDandAutism %>% bind_rows(compareDDandID,
                                                              compareDDandADHD,
                                                              compareDDandLD)



compareIDandLD <- disorderData %>% compareConditions("IntellectualDisability",
                                                     "LearningDisability",
                                                     "Learning Disability")

compareIDandADHD <- disorderData %>% compareConditions("IntellectualDisability",
                                                       "ADHD",
                                                       "ADHD")

compareIDandDD <- disorderData %>% compareConditions("IntellectualDisability",
                                                     "DevelopmentalDelay",
                                                     "Developmental Delay")

compareIDandAutism <- disorderData %>% compareConditions("IntellectualDisability",
                                                         "Autism",
                                                         "Autism")

completeIDComparisons <- compareIDandAutism %>% bind_rows(compareIDandDD,
                                                          compareIDandADHD,
                                                          compareIDandLD)

allComparisons <- completeADHDComparisons %>% bind_rows(completeDDComparisons,
                                                        completeIDComparisons,
                                                        completeAutismComparisons,
                                                        completeLDComparisons,
                                                        )

heatmap <- allComparisons %>% ggplot(aes(x = FirstCondition, y = SecondCondition, fill = percentage)) +
  geom_tile(
    width = 0.9,
    height = 0.9,
  ) +
  scale_fill_gradient(
    low = "#FCE4EC",
    high = "#AD1457"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y = element_text(size = 10),
    title = element_text(size = 9)
  ) +
  labs(
    title = "Prevalence of different conditions\n in children",
    x = "",
    y = "",
    dictionary = "Percentage"
  ) +
  coord_fixed() +
  geom_text(mapping = aes(label = round(percentage))) 
 
  
heatmap
