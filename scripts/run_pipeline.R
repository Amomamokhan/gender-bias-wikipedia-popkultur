# ==============================================================================
# PROJEKT: Gender Bias in der Wikipedia - GESAMT-PIPELINE (Master-Skript)
# ==============================================================================

rm(list = ls())
cat("\014") 
start_total <- Sys.time()
cat("======================================================================\n")
cat("      STARTE DIE KOMPLETTE PIPELINE: GENDER BIAS IN DER WIKIPEDIA     \n")
cat("======================================================================\n\n")

# 1. SCHRITT: Datenerhebung (Skript 1)
cat("[SCHRITT 1/5] Starte Datenerhebung (01_datenerhebung.R)...\n")
start_time <- Sys.time()
tryCatch({
  source("scripts/01_datenerhebung.R")
  cat("\n--> SCHRITT 1 ERFOLGREICH! Zeit:", round(Sys.time() - start_time, 2), "Minuten\n\n")
}, error = function(e) cat("\n[FEHLER] In Schritt 1 abgebrochen:", e$message, "\n"))

# 2. SCHRITT: Repräsentations-Analyse (Skript 2)
cat("----------------------------------------------------------------------\n")
cat("[SCHRITT 2/5] Starte Top-100-Verteilungs-Analyse (02_top100_verteilung.R)...\n")
start_time <- Sys.time()
tryCatch({
  source("scripts/02_top100_verteilung.R")
  cat("\n--> SCHRITT 2 ERFOLGREICH! Zeit:", round(Sys.time() - start_time, 2), "Sekunden\n\n")
}, error = function(e) cat("\n[FEHLER] In Schritt 2 abgebrochen:", e$message, "\n"))

# 3. SCHRITT: Popularitäts-Check via Klickzahlen (Skript 3)
cat("----------------------------------------------------------------------\n")
cat("[SCHRITT 3/5] Starte Popularitäts-Check (03_durschnitt_popularitaet.R)...\n")
start_time <- Sys.time()
tryCatch({
  source("scripts/03_durschnitt_popularitaet.R") 
  cat("\n--> SCHRITT 3 ERFOLGREICH! Zeit:", round(Sys.time() - start_time, 2), "Minuten\n\n")
}, error = function(e) cat("\n[FEHLER] In Schritt 3 abgebrochen:", e$message, "\n"))

# 4. SCHRITT: Rang-Analyse der ersten 5 Frauen (Skript 4)
cat("----------------------------------------------------------------------\n")
cat("[SCHRITT 4/5] Starte Rang-Analyse der Frauen (04_rang_analyse_frauen.R)...\n")
start_time <- Sys.time()
tryCatch({
  source("scripts/04_rang_analyse_frauen.R")
  cat("\n--> SCHRITT 4 ERFOLGREICH! Zeit:", round(Sys.time() - start_time, 2), "Sekunden\n\n")
}, error = function(e) cat("\n[FEHLER] In Schritt 4 abgebrochen:", e$message, "\n"))

# 5. SCHRITT: Inferenzstatistik & Signifikanz (Skript 5)
cat("----------------------------------------------------------------------\n")
cat("[SCHRITT 5/5] Starte t-Test Analyse (05_t-test.R)...\n")
start_time <- Sys.time()
tryCatch({
  source("scripts/05_t-test.R")
  cat("\n--> SCHRITT 5 ERFOLGREICH! Zeit:", round(Sys.time() - start_time, 2), "Sekunden\n\n")
}, error = function(e) cat("\n[FEHLER] In Schritt 5 abgebrochen:", e$message, "\n"))


# PIPELINE-FINALE
cat("======================================================================\n")
cat("            GESAMTE PIPELINE ERFOLGREICH DURCHLAUFEN!                 \n")
cat("      Gesamtdauer:", round(Sys.time() - start_total, 2), "Minuten\n")
cat("======================================================================\n")