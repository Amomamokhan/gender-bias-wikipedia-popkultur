# ==============================================================================
# PROJEKT: Gender Bias in der Wikipedia 
# Skript 00: Abhängigkeiten (Dependencies) installieren
# ==============================================================================
# Hinweis für den Anwender: 
# Bitte führen Sie dieses Skript einmalig aus, bevor Sie die Pipeline starten.
# Es installiert alle nötigen Werkzeuge für die Datenabfrage und Visualisierung.
# ==============================================================================

cat("Prüfe und installiere benötigte R-Pakete...\n\n")

# Liste aller Pakete, die in den Skripten 01 bis 05 verwendet werden:
benoetigte_pakete <- c(
  "WikidataQueryServiceR", # Für die Wikidata SPARQL-Abfragen (Skript 01)
  "httr",                  # Für die Wikipedia API & Pageviews (Skript 01 & 03)
  "jsonlite",              # Um die API-Antworten zu lesen (Skript 01 & 03)
  "dplyr",                 # Für die gesamte Datenmanipulation (Alle Skripte)
  "ggplot2",               # Für alle Diagramme (Alle Skripte)
  "purrr",                 # Für Listen-Operationen (Skript 01)
  "scales",                # Für die Prozent-Achsen im Diagramm (Skript 02)
  "tibble"                 # Für die saubere t-Test-Tabelle (Skript 05)
)

# Schleife: Prüft, ob das Paket schon da ist. Wenn nicht, wird es installiert.
neue_pakete <- benoetigte_pakete[!(benoetigte_pakete %in% installed.packages()[,"Package"])]

if(length(neue_pakete) > 0) {
  cat("Installiere fehlende Pakete:", paste(neue_pakete, collapse = ", "), "\n")
  install.packages(neue_pakete, dependencies = TRUE)
} else {
  cat("Alles perfekt! Alle benötigten Pakete sind bereits auf diesem System installiert.\n")
}

cat("\nSystem ist bereit. Sie können nun 'run_pipeline.R' starten.\n")