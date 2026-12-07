# 02_itemanalyse.R
# Itemanalyse der Pilotdaten (Seminararbeit, Kapitel 5)

library(dplyr)
library(psych)

Daten_Pretest_Seminar_items <- readRDS("daten/bereinigt/Daten_Pretest_Seminar_items.rds")

items <- Daten_Pretest_Seminar_items |> select(WI1:SI5)

# Deskriptive Kennwerte pro Item (Tabelle 1)
deskriptiv <- data.frame(
  M             = sapply(items, mean),
  SD            = sapply(items, sd),
  Min           = sapply(items, min),
  Max           = sapply(items, max),
  Schiefe       = sapply(items, skew),
  Schwierigkeit = sapply(items, function(x) (mean(x) - 1) / 6 * 100),
  Prozent_7     = sapply(items, function(x) mean(x == 7) * 100),
  Prozent_6_7   = sapply(items, function(x) mean(x >= 6) * 100)
)

round(deskriptiv, 2)

# Trennschärfen und interne Konsistenz pro Subskala
wi <- items |> select(WI1:WI8)
si <- items |> select(SI1:SI5)

alpha_wi <- alpha(wi)
alpha_si <- alpha(si)

# Cronbachs Alpha der beiden Subskalen
round(c(WI = alpha_wi$total$raw_alpha, SI = alpha_si$total$raw_alpha), 2)

# Mittlere Inter-Item-Korrelation der beiden Subskalen
round(c(WI = alpha_wi$total$average_r, SI = alpha_si$total$average_r), 2)

# Warrior-Orientierung: Trennschärfe und Alpha bei Ausschluss des Items (Tabelle 2)
round(data.frame(Trennschaerfe   = alpha_wi$item.stats$r.drop,
                 Alpha_ohne_Item = alpha_wi$alpha.drop$raw_alpha,
                 row.names = names(wi)), 2)

# Identifikation: Trennschärfe und Alpha bei Ausschluss des Items (Tabelle 2)
round(data.frame(Trennschaerfe   = alpha_si$item.stats$r.drop,
                 Alpha_ohne_Item = alpha_si$alpha.drop$raw_alpha,
                 row.names = names(si)), 2)

# Konsistenz der vollständigen und reduzierten Skalen mit 95%-Konfidenzintervall
wi_red <- wi |> select(-WI2, -WI8)
si_red <- si |> select(-SI5)

ci_tabelle <- rbind(
  WI_8_Items = unlist(alpha.ci(alpha(wi)$total$raw_alpha,     n.obs = 49, n.var = 8)),
  WI_6_Items = unlist(alpha.ci(alpha(wi_red)$total$raw_alpha, n.obs = 49, n.var = 6)),
  SI_5_Items = unlist(alpha.ci(alpha(si)$total$raw_alpha,     n.obs = 49, n.var = 5)),
  SI_4_Items = unlist(alpha.ci(alpha(si_red)$total$raw_alpha, n.obs = 49, n.var = 4))
)

round(ci_tabelle, 2)

# Mittlere Inter-Item-Korrelation der reduzierten Skalen
round(c(WI_6_Items = alpha(wi_red)$total$average_r,
        SI_4_Items = alpha(si_red)$total$average_r), 2)

# Korrelationsmatrix der Items (Tabelle B1)
round(cor(items), 2)

# Unterscheidbarkeit der Subskalen (A2): mittlere Korrelation mit eigener vs. anderer Subskala
r    <- cor(items)
n_wi <- ncol(wi)
n_si <- ncol(si)
eigene <- c(sapply(1:n_wi, function(i) mean(r[i, setdiff(1:n_wi, i)])),
            sapply(1:n_si, function(i) mean(r[n_wi + i, n_wi + setdiff(1:n_si, i)])))
andere <- c(sapply(1:n_wi, function(i) mean(r[i, n_wi + 1:n_si])),
            sapply(1:n_si, function(i) mean(r[n_wi + i, 1:n_wi])))
abgrenzung <- data.frame(item     = colnames(r),
                         eigene   = round(eigene, 2),
                         andere   = round(andere, 2),
                         erfuellt = eigene > andere)
abgrenzung

# Skalenwerte pro Person (Mittelwert der Items)
Daten_Pretest_Seminar_items <- Daten_Pretest_Seminar_items |>
  mutate(WI_skala = rowMeans(across(WI1:WI8)),
         SI_skala = rowMeans(across(SI1:SI5)))

skalen <- Daten_Pretest_Seminar_items |> select(WI_skala, SI_skala)

# Deskriptive Kennwerte der Skalenwerte
round(data.frame(
  M           = sapply(skalen, mean),
  SD          = sapply(skalen, sd),
  Min         = sapply(skalen, min),
  Max         = sapply(skalen, max),
  Schiefe     = sapply(skalen, skew),
  Prozent_max = sapply(skalen, function(x) mean(x == 7) * 100)
), 2)

# Korrelation zwischen den Subskalen mit Signifikanztest
cor.test(skalen$WI_skala, skalen$SI_skala)

# Kennwerte für die Stichprobenbeschreibung (Abschnitt 5.2)

# Dienstmotivation: Anzahl und Prozent
table(Daten_Pretest_Seminar_items$dienstmotivation)
round(prop.table(table(Daten_Pretest_Seminar_items$dienstmotivation)) * 100, 1)

# Bearbeitungsdauer in Minuten: Median und Spannweite
dauer <- Daten_Pretest_Seminar_items$duration / 60
round(c(Median = median(dauer), Min = min(dauer), Max = max(dauer)), 1)

# Prüfung auf gleichförmiges Antwortverhalten
# (keine Serienlänge, da die Items innerhalb der Subskalen randomisiert dargeboten wurden)
antwortmuster <- data.frame(
  lfdn              = Daten_Pretest_Seminar_items$lfdn,
  dauer_min         = round(dauer, 1),
  streuung          = round(apply(items, 1, sd), 2),
  anzahl_kategorien = apply(items, 1, function(x) length(unique(x)))
)

# Überblick über alle Personen
summary(antwortmuster[, c("streuung", "anzahl_kategorien")])

# Auffällige Personen: sehr geringe Streuung
antwortmuster[antwortmuster$streuung < 0.5, ]

# Die fünf schnellsten Personen
head(antwortmuster[order(antwortmuster$dauer_min), ], 5)
