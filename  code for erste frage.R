


child <- child24

# Erste Zeile als Spaltennamen verwenden
#Problematisch:Variablennamen als eine Beobachtung betrachtet
colnames(child) <- as.character(unlist(child[1, ]))

# Erste Zeile entfernen
child <- child[-1, ]

# Datentypen korrigieren
child[] <- lapply(child, function(x) {
  type.convert(as.character(x), as.is = TRUE)
})

# Kontrolle
dim(child)
head(names(child))
"AGEP_C" %in% names(child)

# Relevante Variablen ehtscheiden
child <- child %>%
  select(
    AGEP_C,
    SEX_C,
    ADHDEV_C,
    IDEV1_C,
    ASDEV_C,
    DDEV_C,
    LDEV_C
  )

child <- child %>%
  rename(
    Age = AGEP_C,
    Gender = SEX_C,
    ADHD = ADHDEV_C,
    Intellectual = IDEV1_C,
    Autism = ASDEV_C,
    Developmental = DDEV_C,
    Learning = LDEV_C
  )

View(child)

# Fehlende Werte
colSums(is.na(child))

# Häufigkeiten
table(child$Age, useNA = "always")
table(child$Gender, useNA = "always")
table(child$ADHD, useNA = "always")
table(child$Intellectual, useNA = "always")
table(child$Autism, useNA = "always")
table(child$Developmental, useNA = "always")
table(child$Learning, useNA = "always")


#Geschlecht waehlen
child <- child %>%
  filter(Gender %in% c(1, 2))


#Geschlecht kategorisieren
child$Gender <- factor(
  child$Gender,
  levels = c(1, 2),
  labels = c("Male", "Female")
)

table(child$Gender)

## Umwandlung der Diagnosevariablen in Faktoren
child <- child %>%
  mutate(
    across(
      c(ADHD, Intellectual, Autism,
        Developmental, Learning),
      ~ factor(.x,
               levels = c(1, 2),
               labels = c("Yes", "No"))
    )
  )

summary(child)


# Alter gruppieren
child$Age_group <- cut(
  child$Age,
  breaks = c(0, 2, 6, 12, 18),
  labels = c("0-1", "2-5", "6-11", "12-17"),
  right = FALSE
)

View(child)

# Altersverteilung
table(child$Age_group)

# Geschlechtsverteilung
table(child$Gender)

# Alter und Geschlecht
table(child$Age_group, child$Gender)

# Relative Häufigkeiten
prop.table(table(child$Age_group))

prop.table(table(child$Gender))


child_long <- child %>%
  pivot_longer(
    cols = c(ADHD, Intellectual, Autism, Developmental, Learning),
    names_to = "Disorder",
    values_to = "Diagnosis"
  )

result_de <- result %>%
  mutate(
    Disorder = recode(
      Disorder,
      "ADHD" = "ADHS",
      "Autism" = "Autismus",
      "Developmental" = "Entwicklungsverzögerung",
      "Intellectual" = "Intellektuelle Beeinträchtigung",
      "Learning" = "Lernstörung"
    ),
    Gender = recode(
      Gender,
      "Male" = "Männlich",
      "Female" = "Weiblich"
    )
  )

ggplot(result_de,
       aes(x = Age_group,
           y = Percentage,
           fill = Gender)) +
  geom_col(position = "dodge") +
  geom_text(
    aes(label = paste0(Percentage, "%")),
    position = position_dodge(width = 0.9),
    vjust = -0.5,
    size = 3
  ) +
  facet_wrap(~ Disorder, ncol = 2,axes = "all_x", axis.labels = "all_x") +
  scale_fill_manual(
    values = c("Männlich" = "#3568A8",
               "Weiblich" = "#A64F79")
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Berichtete Entwicklungsstörungen nach Altersgruppe und Geschlecht",
    x = "Altersgruppe",
    y = "Prozentsatz (%)",
    fill = "Geschlecht"
  ) +
  theme_minimal()+
  # Die Gestaltung der Rahmen um die einzelnen Teilgrafiken
  # wurde mithilfe von ChatGPT umgesetzt, da ich mit
  # den entsprechenden Funktionen noch nicht vertraut bin.
  theme(
    panel.border = element_rect(
      colour = "grey50",
      fill = NA,
      linewidth = 0.8
    ),
    panel.spacing = unit(1.2, "cm")
  )

# Definiere eine Funktion von Personkontingenzkoeffizient um die Staerker des Zusammenhang zu messen
Pearson_K <- function(tab) {
  
  # Leere Zeilen und Spalten entfernen
  tab <- tab[rowSums(tab) > 0,
             colSums(tab) > 0, drop = FALSE]
  
  chi2 <- as.numeric(chisq.test(tab, correct = FALSE)$statistic)
  
  n <- sum(tab)
  
  K <- sqrt(chi2 / (chi2 + n))
  
  return(K)
}

#
zusammenhang <- child_long %>%
  filter(Age >= 2, !is.na(Diagnosis)) %>%
  group_by(Disorder) %>%
  summarise(
    K_Alter = Pearson_K(table(Age_group, Diagnosis)),
    K_Geschlecht = Pearson_K(table(Gender, Diagnosis)),
    .groups = "drop"
  )

View(zusammenhang)

zusammenhang_long <- zusammenhang %>%
  pivot_longer(
    cols = c(K_Alter, K_Geschlecht),
    names_to = "Variable",
    values_to = "K"
  ) %>%
  mutate(
    Variable = recode(
      Variable,
      "K_Alter" = "Altersgruppe",
      "K_Geschlecht" = "Geschlecht"
    )
  )

ggplot(zusammenhang_long,
       aes(x = Disorder, y = K, fill = Variable)) +
  geom_col(position = "dodge") +
  geom_text(
    aes(label = round(K, 3)),
    position = position_dodge(width = 0.9),
    vjust = -0.5
  ) +
  scale_fill_manual(
    values = c("Altersgruppe" = "#3568A8",
               "Geschlecht" = "#A64F79")
  ) +
  scale_y_continuous(limits = c(0, 0.75)) +
  labs(
    title = "Stärke der Zusammenhänge",
    subtitle = "Pearsonscher Kontingenzkoeffizient",
    x = "Entwicklungsstörung",
    y = "Kontingenzkoeffizient K",
    fill = "Variable"
  ) +
  theme_minimal()








