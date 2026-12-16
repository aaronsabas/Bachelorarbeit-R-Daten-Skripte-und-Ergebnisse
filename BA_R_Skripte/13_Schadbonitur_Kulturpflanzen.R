# ============================================================================
# Bachelorarbeit Aaron Sabas
# Ergänzungsanalyse 4: Schadbonitur der Kulturpflanzen
# ============================================================================
#
# Dieses Skript erstellt den noch fehlenden eigenständigen Ergebnisteil zur
# Schadbonitur der 300 Kulturpflanzen. Es beschreibt:
#
# - Schadumfang und Schadstufen,
# - Anzahl der Fraßstellen,
# - Baumalter, Baumhöhe und Wurzelhalsdurchmesser,
# - Unterschiede der beobachteten Werte zwischen den drei Flächen,
# - Zusammensetzung der aufgenommenen Kulturpflanzenarten.
#
# Die Flächen unterscheiden sich gleichzeitig in Kulturbaumart, Alter und
# weiteren Habitatbedingungen. Deshalb werden Flächenunterschiede hier bewusst
# deskriptiv dargestellt und nicht als kausaler Effekt einer einzelnen
# Eigenschaft interpretiert.
#
# Die Exceldatei wird nicht verändert.
#
# START:
# 1. Dieses Skript in RStudio öffnen.
# 2. Oben im Skriptfenster auf "Source" klicken.
# 3. BA_Datensatz_R_Master_aktualisiert.xlsx auswählen.
# 4. Ergebnisse stehen anschließend im Ordner
#    R_Ergebnisse_Schadbonitur neben der Exceldatei.


# 1. Pakete -----------------------------------------------------------------

pakete <- c("readxl", "dplyr", "ggplot2", "tidyr")

fehlende_pakete <- pakete[
  !vapply(pakete, requireNamespace, logical(1), quietly = TRUE)
]

if (length(fehlende_pakete) > 0) {
  install.packages(fehlende_pakete, repos = "https://cloud.r-project.org")
}

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(ggplot2)
  library(tidyr)
})

# Exakte Stufenfarben aus dem Excel-Erfassungsprotokoll. Die Namen entsprechen
# den numerischen Faktorstufen der Schadbonitur.
farben_schadstufen <- c(
  "0" = "#3A7D22",
  "1" = "#8ED973",
  "2" = "#F2AA84",
  "3" = "#C04F15"
)

# Sämtliche Beschriftungen bleiben schwarz.
theme_schrift_schwarz <- theme(
  text = element_text(colour = "black"),
  plot.title = element_text(colour = "black"),
  plot.subtitle = element_text(colour = "black"),
  axis.title = element_text(colour = "black"),
  axis.text = element_text(colour = "black"),
  legend.title = element_text(colour = "black"),
  legend.text = element_text(colour = "black")
)


# 2. Datei auswählen und Daten einlesen -------------------------------------

datei <- file.choose()

ausgabeordner <- file.path(dirname(datei), "R_Ergebnisse_Schadbonitur")
dir.create(ausgabeordner, showWarnings = FALSE, recursive = TRUE)

schaden <- read_excel(
  datei,
  sheet = "08_Schadbonitur",
  col_types = "text"
) |>
  mutate(
    flaeche_id = factor(flaeche_id, levels = c("F1", "F2", "F3")),
    schadstufe = as.integer(schadstufe),
    anzahl_frassstellen = as.integer(anzahl_frassstellen),
    wurzelhalsdurchmesser_cm = as.numeric(wurzelhalsdurchmesser_cm),
    baumhoehe_m = as.numeric(baumhoehe_m),
    baumalter_jahre = as.numeric(baumalter_jahre),
    entfernung_zum_strauss_m = as.numeric(entfernung_zum_strauss_m),
    geschaedigt = schadstufe > 0
  )


# 3. Automatische Datenprüfung ----------------------------------------------

if (nrow(schaden) != 300 || n_distinct(schaden$kulturpflanze_id) != 300) {
  stop("Die Schadbonitur enthält nicht genau 300 eindeutige Kulturpflanzen.")
}

anzahl_je_strauss <- schaden |>
  count(strauss_id, name = "n")

if (nrow(anzahl_je_strauss) != 60 || any(anzahl_je_strauss$n != 5)) {
  stop("Nicht jedem der 60 Sträuße sind genau fünf Kulturpflanzen zugeordnet.")
}

if (any(is.na(schaden$schadstufe)) || any(!schaden$schadstufe %in% 0:3)) {
  stop("Mindestens eine Schadstufe fehlt oder liegt außerhalb von 0 bis 3.")
}

if (
  any(
    schaden$schadstufe == 0 &
      schaden$anzahl_frassstellen > 0,
    na.rm = TRUE
  )
) {
  stop("Widerspruch: Schadstufe 0 bei gleichzeitig positiver Fraßstellenzahl.")
}


# 4. Hilfsfunktionen ---------------------------------------------------------

binom_ci <- function(x, n) {
  if (n == 0) return(c(NA_real_, NA_real_))
  binom.test(x, n)$conf.int
}

mittel_sd <- function(x, stellen = 2) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_character_)
  paste0(
    round(mean(x), stellen),
    " ± ",
    round(sd(x), stellen)
  )
}

median_spannweite <- function(x, stellen = 2) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_character_)
  paste0(
    round(median(x), stellen),
    " (",
    round(min(x), stellen),
    "–",
    round(max(x), stellen),
    ")"
  )
}


# 5. Schadumfang nach Fläche ------------------------------------------------

schadumfang_flaeche <- schaden |>
  group_by(flaeche_id) |>
  summarise(
    n_kulturpflanzen = n(),
    n_geschaedigt = sum(geschaedigt),
    anteil_geschaedigt = mean(geschaedigt),
    frassstellen_summe = sum(anzahl_frassstellen, na.rm = TRUE),
    frassstellen_mittel_alle = mean(anzahl_frassstellen, na.rm = TRUE),
    frassstellen_median_alle = median(anzahl_frassstellen, na.rm = TRUE),
    maximale_schadstufe = max(schadstufe, na.rm = TRUE),
    .groups = "drop"
  ) |>
  rowwise() |>
  mutate(
    ci_unten = binom_ci(n_geschaedigt, n_kulturpflanzen)[1],
    ci_oben = binom_ci(n_geschaedigt, n_kulturpflanzen)[2]
  ) |>
  ungroup()

schadstufen_flaeche <- schaden |>
  count(flaeche_id, schadstufe, name = "n") |>
  complete(
    flaeche_id,
    schadstufe = 0:3,
    fill = list(n = 0)
  ) |>
  group_by(flaeche_id) |>
  mutate(anteil = n / sum(n)) |>
  ungroup()

frassstellen_positiv_flaeche <- schaden |>
  filter(anzahl_frassstellen > 0) |>
  group_by(flaeche_id) |>
  summarise(
    n_geschaedigte_pflanzen = n(),
    mittelwert_frassstellen = mean(anzahl_frassstellen),
    median_frassstellen = median(anzahl_frassstellen),
    q1_frassstellen = quantile(anzahl_frassstellen, 0.25),
    q3_frassstellen = quantile(anzahl_frassstellen, 0.75),
    maximum_frassstellen = max(anzahl_frassstellen),
    .groups = "drop"
  )

write.csv2(
  schadumfang_flaeche,
  file.path(ausgabeordner, "01_Schadumfang_je_Flaeche.csv"),
  row.names = FALSE
)

write.csv2(
  schadstufen_flaeche,
  file.path(ausgabeordner, "02_Schadstufen_je_Flaeche.csv"),
  row.names = FALSE
)

write.csv2(
  frassstellen_positiv_flaeche,
  file.path(
    ausgabeordner,
    "03_Frassstellen_geschaedigte_Kulturpflanzen.csv"
  ),
  row.names = FALSE
)


# 6. Alter, Höhe und Wurzelhalsdurchmesser ----------------------------------

struktur_flaeche <- schaden |>
  group_by(flaeche_id) |>
  summarise(
    n = n(),
    alter_mittel_sd_jahre = mittel_sd(baumalter_jahre, 1),
    alter_median_spannweite_jahre = median_spannweite(baumalter_jahre, 1),
    hoehe_mittel_sd_m = mittel_sd(baumhoehe_m, 2),
    hoehe_median_spannweite_m = median_spannweite(baumhoehe_m, 2),
    whd_mittel_sd_cm = mittel_sd(wurzelhalsdurchmesser_cm, 2),
    whd_median_spannweite_cm = median_spannweite(
      wurzelhalsdurchmesser_cm,
      2
    ),
    entfernung_mittel_sd_m = mittel_sd(entfernung_zum_strauss_m, 2),
    entfernung_median_spannweite_m = median_spannweite(
      entfernung_zum_strauss_m,
      2
    ),
    .groups = "drop"
  )

struktur_art <- schaden |>
  group_by(
    flaeche_id,
    deutscher_artname,
    wissenschaftlicher_artname
  ) |>
  summarise(
    n = n(),
    n_geschaedigt = sum(geschaedigt),
    anteil_geschaedigt = mean(geschaedigt),
    alter_median_jahre = median(baumalter_jahre, na.rm = TRUE),
    hoehe_mittel_m = mean(baumhoehe_m, na.rm = TRUE),
    whd_mittel_cm = mean(wurzelhalsdurchmesser_cm, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(flaeche_id, desc(n), deutscher_artname)

write.csv2(
  struktur_flaeche,
  file.path(ausgabeordner, "04_Kulturpflanzenstruktur_je_Flaeche.csv"),
  row.names = FALSE
)

write.csv2(
  struktur_art,
  file.path(ausgabeordner, "05_Kulturpflanzenarten_je_Flaeche.csv"),
  row.names = FALSE
)


# 7. Zusammenfassung pro Strauß ---------------------------------------------

# Diese Tabelle kann später explorativ mit der Steckreiserannahme verbunden
# werden. Sie wird hier nur erzeugt; aus der zeitlich späteren Schadbonitur wird
# kein kausaler Einfluss auf die vorherige Steckreiserannahme behauptet.
schaden_strauss <- schaden |>
  group_by(strauss_id, flaeche_id, reihe_id, strauss_nr) |>
  summarise(
    n_kulturpflanzen = n(),
    n_geschaedigt = sum(geschaedigt),
    anteil_geschaedigt = mean(geschaedigt),
    maximale_schadstufe = max(schadstufe, na.rm = TRUE),
    frassstellen_summe = sum(anzahl_frassstellen, na.rm = TRUE),
    mittleres_alter_jahre = mean(baumalter_jahre, na.rm = TRUE),
    mittlere_baumhoehe_m = mean(baumhoehe_m, na.rm = TRUE),
    mittlerer_whd_cm = mean(wurzelhalsdurchmesser_cm, na.rm = TRUE),
    .groups = "drop"
  )

write.csv2(
  schaden_strauss,
  file.path(ausgabeordner, "06_Schadbonitur_zusammengefasst_je_Strauß.csv"),
  row.names = FALSE
)


# 8. Abbildungen ------------------------------------------------------------

abb_anteil <- ggplot(
  schadumfang_flaeche,
  aes(x = flaeche_id, y = anteil_geschaedigt)
) +
  geom_col(width = 0.65, fill = "#C55A11") +
  geom_errorbar(
    aes(ymin = ci_unten, ymax = ci_oben),
    width = 0.16,
    linewidth = 0.8
  ) +
  geom_text(
    aes(
      label = paste0(
        n_geschaedigt,
        "/",
        n_kulturpflanzen,
        " (",
        round(100 * anteil_geschaedigt, 1),
        " %)"
      )
    ),
    vjust = -0.5,
    size = 4
  ) +
  scale_y_continuous(
    labels = function(x) paste0(round(100 * x), " %"),
    limits = c(0, 1),
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    x = "Versuchsfläche",
    y = "Anteil geschädigter Kulturpflanzen",
    title = "Schadumfang der Kulturpflanzen",
    subtitle = "Fehlerbalken: exakte 95%-Konfidenzintervalle"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank()) +
  theme_schrift_schwarz

ggsave(
  file.path(ausgabeordner, "Abbildung_Schadumfang_je_Flaeche.png"),
  abb_anteil,
  width = 17,
  height = 11,
  units = "cm",
  dpi = 300
)

abb_stufen <- ggplot(
  schadstufen_flaeche,
  aes(x = flaeche_id, y = anteil, fill = factor(schadstufe))
) +
  geom_col(width = 0.68) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), " %")) +
  scale_fill_manual(
    values = farben_schadstufen,
    limits = names(farben_schadstufen),
    drop = FALSE
  ) +
  labs(
    x = "Versuchsfläche",
    y = "Anteil der Kulturpflanzen",
    fill = "Schadstufe",
    title = "Verteilung der Schadstufen der Kulturpflanzen"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank()) +
  theme_schrift_schwarz

ggsave(
  file.path(ausgabeordner, "Abbildung_Schadstufen_je_Flaeche.png"),
  abb_stufen,
  width = 17,
  height = 11,
  units = "cm",
  dpi = 300
)


# 9. Verständliche Zusammenfassung -----------------------------------------

gesamt_geschaedigt <- sum(schaden$geschaedigt)

zusammenfassung <- c(
  "DESKRIPTIVE AUSWERTUNG DER SCHADBONITUR",
  "========================================",
  "",
  paste0("Kulturpflanzen insgesamt: ", nrow(schaden)),
  paste0("Sträuße mit jeweils fünf Kulturpflanzen: ", nrow(anzahl_je_strauss)),
  paste0(
    "Geschädigte Kulturpflanzen insgesamt: ",
    gesamt_geschaedigt,
    " (",
    round(100 * mean(schaden$geschaedigt), 1),
    " %)"
  ),
  "",
  "Die wichtigsten Dateien sind:",
  "01_Schadumfang_je_Flaeche.csv",
  "02_Schadstufen_je_Flaeche.csv",
  "04_Kulturpflanzenstruktur_je_Flaeche.csv",
  "05_Kulturpflanzenarten_je_Flaeche.csv",
  "",
  paste(
    "Die beobachteten Flächenunterschiede dürfen nicht automatisch als",
    "Ursache-Wirkungs-Beziehung interpretiert werden, weil Fläche, Baumarten,",
    "Alter und weitere Habitatmerkmale miteinander verbunden sind."
  )
)

writeLines(
  zusammenfassung,
  file.path(ausgabeordner, "00_Zusammenfassung_Schadbonitur.txt")
)

capture.output(
  sessionInfo(),
  file = file.path(ausgabeordner, "R_SessionInfo_Schadbonitur.txt")
)

message("Schadbonitur-Auswertung abgeschlossen.")
message("Ergebnisse liegen in: ", ausgabeordner)
message("Beginne mit 00_Zusammenfassung_Schadbonitur.txt")
