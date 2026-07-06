# ==============================================================================
# PROJEKT: Gender Bias - Inferenzstatistik / t-Test (Skript 05)
# Ziel: Mathematischer Beweis für signifikante Unterschiede in den Artikelgrößen
# Methode: Welch-t-Test mit Benjamini-Hochberg P-Wert-Anpassung
# Stand: 01.06.2026
# ==============================================================================

# BLOCK 0: Die Werkzeuge
library(dplyr)
library(tibble)

# 1. Daten-Import: Basis laden
# Wir ziehen uns die Rohdaten aus Skript 1, in denen alle Artikelgrößen liegen.
if (file.exists("data/raw_gender_bias_data.csv")) {
  final_data <- read.csv("data/raw_gender_bias_data.csv")
  cat("Daten erfolgreich geladen. Starte t-Test-Berechnungen...\n")
} else {
  stop("FEHLER: 'data/raw_gender_bias_data.csv' wurde nicht gefunden!")
}


# 2. Die t-Test-Maschine (Gruppenweiser t-Test)
# Wir gehen jede Berufsrolle einzeln durch und jagen die Artikelgrößen durch den t-Test.
test_resultate <- final_data2 %>%
  group_by(role) %>%
  group_modify(~ {
    # Bereinigung: Fehlende Werte (NAs) pro Berufsrolle rauswerfen
    dat <- .x %>% filter(!is.na(size_kb), !is.na(geschlecht))
    
    # Stichprobengröße (n) pro Geschlecht zählen
    n_w <- sum(dat$geschlecht == "Weiblich")
    n_m <- sum(dat$geschlecht == "Männlich")
    
    # Der eigentliche t-Test (Welch-t-Test, da wir ungleiche Varianzen annehmen)
    tt <- t.test(size_kb ~ geschlecht, data = dat, var.equal = FALSE)
    
    # Die Ergebnisse des t-Tests sauber in eine Tabellenzeile schreiben
    tibble(
      n_weiblich = n_w,
      n_maennlich = n_m,
      mean_weiblich = mean(dat$size_kb[dat$geschlecht == "Weiblich"], na.rm = TRUE),
      mean_maennlich = mean(dat$size_kb[dat$geschlecht == "Männlich"], na.rm = TRUE),
      mean_diff = mean_maennlich - mean_weiblich, # Wie viel KB sind Männer-Artikel im Schnitt größer?
      t_statistic = unname(tt$statistic),         # Der t-Wert (Stärke des Unterschieds)
      df = unname(tt$parameter),                  # Freiheitsgrade (Degrees of Freedom)
      p_value = tt$p.value,                       # Der klassische P-Wert
      signif = ifelse(tt$p.value < 0.05, "ja", "nein")
    )
  }) %>%
  ungroup() %>%
  
  # Schritt 3: Die Benjamini-Hochberg-Korrektur (BH)
  # Schützt uns vor falscher Signifikanz, weil wir den Test 6-mal wiederholen.
  mutate(
    p_value_adj_bh = p.adjust(p_value, method = "BH"),
    signif_adj_bh = ifelse(!is.na(p_value_adj_bh) & p_value_adj_bh < 0.05, "ja", "nein")
  ) %>%
  # Sortieren: Die eindeutigsten Ergebnisse landen ganz oben
  arrange(p_value)

# 4. Speichern und Anzeigen
write.csv(test_resultate, "data/t_test_gender_bias_nach_rolle.csv", row.names = FALSE)

cat("\n--- INFERENZSTATISTISCHE ERGEBNISSE (t-Test) ---\n")
print(test_resultate)
cat("\nERFOLG! t-Test-Ergebnisse in 'data/t_test_gender_bias_nach_rolle.csv' gespeichert.\n")