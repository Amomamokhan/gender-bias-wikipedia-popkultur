# ==============================================================================
# PROJEKT: Gender Bias in der Wikipedia 
# Skript 00: Abhängigkeiten (Dependencies) installieren
# ==============================================================================
# Hinweis für den Anwender: 
# Bitte führen Sie dieses Skript einmalig aus, bevor Sie die Pipeline starten.
# Es installiert alle nötigen Werkzeuge für die Datenabfrage und Visualisierung.
# ==============================================================================

cat("Prüfe und installiere benötigte R-Pakete...\n\n")

# 1. SONDERFALL: WikidataQueryServiceR (Download via GitHub)
# Dafür brauchen wir das Hilfspaket 'remotes'
if (!requireNamespace("remotes", quietly = TRUE)) {
  cat("Installiere Hilfspaket 'remotes' für den GitHub-Download...\n")
  install.packages("remotes")
}

# Prüfen und Installieren von WikidataQueryServiceR
if (!requireNamespace("WikidataQueryServiceR", quietly = TRUE)) {
  cat("Installiere 'WikidataQueryServiceR' direkt von GitHub...\n")
  remotes::install_github("bearloga/WikidataQueryServiceR")
} else {
  cat("OK: 'WikidataQueryServiceR' ist bereits installiert.\n")
}

# 2. STANDARD-PAKETE: Liste aller Pakete, die über das normale CRAN verfügbar sind
benoetigte_pakete <- c(
  "httr",                  # Für die Wikipedia API & Pageviews (Skript 01 & 03)
  "jsonlite",              # Um die API-Antworten zu lesen (Skript 01 & 03)
  "dplyr",                 # Für die gesamte Datenmanipulation (Alle Skripte)
  "ggplot2",               # Für alle Diagramme (Alle Skripte)
  "purrr",                 # Für Listen-Operationen (Skript 01)
  "scales",                # Für die Prozent-Achsen im Diagramm (Skript 02)
  "tibble"                 # Für die saubere Tabellen-Erstellung (Skript 01)
)

# Schleife: Prüft, ob das Paket schon da ist. Wenn nicht, wird es installiert.
neue_pakete <- benoetigte_pakete[!(benoetigte_pakete %in% installed.packages()[,"Package"])]

if(length(neue_pakete) > 0) {
  cat("Installiere fehlende Standard-Pakete:", paste(neue_pakete, collapse = ", "), "\n")
  install.packages(neue_pakete, dependencies = TRUE)
} else {
  cat("OK: Alle restlichen Standard-Pakete sind bereits installiert.\n")
}

cat("\nSystem ist bereit. Sie können nun 'run_pipeline.R' starten.\n")