# ==============================================================================
# PROJEKT: Gender Bias - Rang-Analyse der ersten 5 Frauen (Skript 04)
# Ziel: Messen, ab welchem Rang Frauen einsteigen und wie viele Männer davor sind
# Methode: Lokale Auswertung basierend auf Sitelinks (Globale Popularität)
# Stand: 31.05.2026
# ==============================================================================

# BLOCK 0: Die Werkzeuge
library(dplyr)
library(ggplot2)

# 1. Daten-Import
if (file.exists("data/raw_gender_bias_data.csv")) {
  raw_data <- read.csv("data/raw_gender_bias_data.csv")
  cat("Daten erfolgreich geladen. Starte Rang-Analyse...\n")
} else {
  stop("FEHLER: 'data/raw_gender_bias_data.csv' wurde nicht gefunden!")
}

# 2. Ränge berechnen und die ersten 5 Frauen pro Kategorie herausfiltern
rang_analyse <- raw_data %>%
  group_by(role) %>%
  # Alle Personen einer Rolle nach weltweiten Sitelinks sortieren (wichtigste zuerst)
  arrange(desc(sitelinks)) %>%
  # Einen fortlaufenden Rang von 1 bis max. 300 vergeben
  mutate(rang = row_number()) %>%
  # Jetzt zählen wir für jede Zeile, wie viele MÄNNER bisher (über dieser Zeile) kamen
  mutate(maenner_davor = cumsum(geschlecht == "Männlich")) %>%
  ungroup() %>%
  # Jetzt filtern wir heraus: Wir wollen NUR die Frauen sehen
  filter(geschlecht == "Weiblich") %>%
  group_by(role) %>%
  # Von den Frauen nehmen wir exakt die ersten 5 Plätze
  slice_head(n = 5) %>%
  # Wir nummerieren die Frauen durch (Frau 1, Frau 2, ..., Frau 5)
  mutate(frauen_nummer = paste0(row_number(), ". Frau")) %>%
  ungroup()

# 3. Ergebnisse als CSV speichern (perfekt für Tabellen im Text!)
write.csv(rang_analyse, "data/erstefuenf_frauen_raenge.csv", row.names = FALSE)

# 4. Visualisierung: Wo steigen die Frauen ein?
# Wir zeichnen ein Punktdiagramm, das die Ränge (1 bis 50+) der Frauen zeigt.
plot_raenge <- ggplot(rang_analyse, aes(x = role, y = rang, color = frauen_nummer)) +
  # Große Punkte für die Positionen der Frauen
  geom_point(size = 5, alpha = 0.8) +
  # Die Y-Achse umdrehen, damit Rang 1 (der beste Platz!) ganz oben steht
  scale_y_reverse(breaks = c(1, 5, 10, 20, 30, 40, 50, 75, 100)) +
  scale_color_brewer(palette = "Reds", direction = -1) +
  labs(title = "Wann steigen Frauen ein? (Die Top 5 Frauen pro Rolle)",
       subtitle = "Skala invertiert: Platz 1 ist ganz oben | Sortiert nach globalen Sitelinks",
       y = "Globaler Rang im Datensatz", x = "Berufsrolle",
       color = "Hierarchie") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 35, hjust = 1, size = 11),
        panel.grid.minor.y = element_blank(),
        plot.title = element_text(face = "bold", size = 14))

# Grafik speichern
ggsave("visualisierung_rang_einstieg.png", plot_raenge, width = 12, height = 7)

# 5. Spannende Info direkt in der Konsole ausgeben
cat("\n--- KURZÜBERSICHT: DIE ERSTE FRAU PRO KATEGORIE ---\n")
erste_frau <- rang_analyse %>% 
  filter(frauen_nummer == "1. Frau") %>%
  select(role, title, rang, maenner_davor)

print(erste_frau)
cat("\nFERTIG! Daten in 'data/erstefuenf_frauen_raenge.csv' gesichert.")