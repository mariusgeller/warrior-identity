# 01_einlesen.R
# Einlesen der Pilotdaten aus Unipark

library(haven)
library(dplyr)

Daten_Pretest_Seminar <- read_sav("daten/roh/Daten_Pretest_Seminar.sav")

names(Daten_Pretest_Seminar)
# Relevante Variablen auswählen und umbenennen
Daten_Pretest_Seminar_items <- Daten_Pretest_Seminar |>
  select(lfdn, dispcode, duration,
         WI1 = v_9,  WI2 = v_10, WI3 = v_11, WI4 = v_12,
         WI5 = v_13, WI6 = v_14, WI7 = v_15, WI8 = v_16,
         SI1 = v_17, SI2 = v_18, SI3 = v_19, SI4 = v_20, SI5 = v_21,
         dienstmotivation = v_3)

# Items als Zahlen, Dienstmotivation als Kategorie
Daten_Pretest_Seminar_items <- Daten_Pretest_Seminar_items |>
  mutate(across(WI1:SI5, ~ as.numeric(.x)),
         dienstmotivation = factor(as.numeric(dienstmotivation),
                                   levels = c(1, 2),
                                   labels = c("trifft zu", "trifft nicht zu")))

# Kontrolle: Fallzahl und Abschlussstatus (erwartet: 49 Fälle, alle Code 31)
nrow(Daten_Pretest_Seminar_items)
table(Daten_Pretest_Seminar_items$dispcode, useNA = "always")

# Bereinigten Datensatz speichern
saveRDS(Daten_Pretest_Seminar_items, "daten/bereinigt/Daten_Pretest_Seminar_items.rds")
