# ============================================================================
# Bachelorarbeit Aaron Sabas
# Ergänzungsanalyse 2: Fraßstufe an Tag 45
# Korrigierte Version: 30.08.2026
# Ergänzt am 11.10.2026: paarweise Sortenvergleiche nur angenommener Reiser
# Ergänzt am 11.11.2026: Odds Ratios höherer Fraßstufen mit Tukey-Intervallen
# ============================================================================
#
# Dieses Skript untersucht die geordneten Fraßstufen 0 < 1 < 2 < 3.
# Die Stufen werden NICHT wie eine gewöhnliche metrische Zahl behandelt.
#
# Hauptfrage:
# Sind bei bestimmten Apfelsorten höhere Fraßstufen wahrscheinlicher, wenn
# Fläche, Durchmesser und die Gruppierung der fünf Reiser im Strauß
# berücksichtigt werden?
#
# Ergänzende Frage nur unter angenommenen Reisern:
# Ist eine stärkere Schädigung (Stufe 2 oder 3 statt Stufe 1) sortenabhängig?
# Wegen der wenigen höheren Fraßstufen ist diese zweite Analyse explorativ.
# Alle Sortenpaare werden aus diesem binomialen Modell über Wald-z-Tests
# verglichen. Die p-Werte und 95%-Konfidenzintervalle werden nach Tukey
# angepasst. Die Paarvergleiche werden unabhängig vom globalen p-Wert berechnet.
#
# Die 11 durch Sortenmittelwerte ergänzten Durchmesser werden über
# durchmesser_cm_analyse wie vereinbart genauso wie Messwerte verwendet.
# Die Exceldatei wird nicht verändert.
#
# NEU AM 11.11.2026:
# Die zehn paarweisen Vergleiche des ordinalen Modells werden zusätzlich
# als Odds Ratios für höhere Fraßstufen ausgegeben. Die bestehende
# Vergleichsrichtung bleibt erhalten. Die bereits nach Tukey angepassten
# Konfidenzgrenzen werden exponentiert; die p-Werte bleiben unverändert.
# Neue Tabelle: 12_Tukey_OddsRatios_hoehere_Frassstufen.csv
# Die Modellspezifikation, Schätzung und bisherigen Ausgaben bleiben erhalten.
#
# KORREKTUR GEGENÜBER DER ERSTEN VERSION:
# emmeans gibt die vier Antwortkategorien des ordinalen Modells intern als
# 1, 2, 3 und 4 zurück. Diese internen Positionen werden jetzt vor dem Export
# und vor der Abbildung eindeutig auf Stufe 0, Stufe 1, Stufe 2 und Stufe 3
# zurückübersetzt. Es existiert weiterhin keine Fraßstufe 4.
#
# START:
# 1. Dieses Skript in RStudio öffnen.
# 2. Oben im Skriptfenster auf "Source" klicken.
# 3. BA_Datensatz_R_Master_aktualisiert.xlsx auswählen.
# 4. Ergebnisse stehen anschließend im Ordner
#    R_Ergebnisse_Frassstufe_Tag45_korrigiert neben der Exceldatei.


# 1. Pakete -----------------------------------------------------------------

pakete <- c(
  "readxl",
  "dplyr",
  "ggplot2",
  "tidyr",
  "ordinal",
  "lme4",
  "emmeans"
)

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
  library(ordinal)
  library(lme4)
  library(emmeans)
})


# 2. Datei auswählen und Daten einlesen -------------------------------------

datei <- file.choose()

ausgabeordner <- file.path(
  dirname(datei),
  "R_Ergebnisse_Frassstufe_Tag45_korrigiert"
)
dir.create(ausgabeordner, showWarnings = FALSE, recursive = TRUE)

# Einlesen als Text vermeidet readxl-Warnungen aus der gemischten
# Dokumentationsspalte korrektur_hinweis.
frass <- read_excel(
  datei,
  sheet = "05_Frass_long",
  col_types = "text"
)

reiser <- read_excel(
  datei,
  sheet = "04_Reiser",
  col_types = "text"
)

sortenfolge <- c(
  "Cox Orange",
  "Kasseler Renette",
  "Holsteiner Cox",
  "Edelborsdorfer",
  "Elstar"
)

# Exakte Fraßstufenfarben aus dem Excel-Erfassungsprotokoll.
# Die Namen sichern die richtige Zuordnung zu den geordneten Stufen.
farben_stufen <- c(
  "Stufe 0" = "#3A7D22",
  "Stufe 1" = "#8ED973",
  "Stufe 2" = "#F2AA84",
  "Stufe 3" = "#C04F15"
)

frass <- frass |>
  mutate(
    tage_seit_ausbringung = as.numeric(tage_seit_ausbringung),
    frassstufe_reiser = as.integer(frassstufe_reiser),
    apfelsorte = factor(apfelsorte, levels = sortenfolge),
    flaeche_id = factor(flaeche_id, levels = c("F1", "F2", "F3"))
  )

reiser <- reiser |>
  transmute(
    reiser_id,
    durchmesser_cm_analyse = as.numeric(durchmesser_cm_analyse)
  )

endpunkt45 <- frass |>
  filter(tage_seit_ausbringung == 45) |>
  select(
    reiser_id,
    strauss_id,
    flaeche_id,
    apfelsorte,
    frassstufe_reiser
  ) |>
  left_join(reiser, by = "reiser_id") |>
  mutate(
    durchmesser_01cm = durchmesser_cm_analyse / 0.1,
    frassstufe_ord = ordered(
      frassstufe_reiser,
      levels = 0:3,
      labels = c("Stufe 0", "Stufe 1", "Stufe 2", "Stufe 3")
    )
  )


# 3. Automatische Datenprüfung ----------------------------------------------

if (nrow(endpunkt45) != 300 || n_distinct(endpunkt45$reiser_id) != 300) {
  stop("Tag 45 enthält nicht genau 300 eindeutige Reiser.")
}

if (any(is.na(endpunkt45$frassstufe_reiser))) {
  stop("An Tag 45 fehlt mindestens eine Fraßstufe.")
}

if (any(!endpunkt45$frassstufe_reiser %in% 0:3)) {
  stop("An Tag 45 liegt eine Fraßstufe außerhalb von 0 bis 3 vor.")
}

if (any(is.na(endpunkt45$durchmesser_cm_analyse))) {
  stop("Nicht für alle 300 Reiser liegt ein Analyse-Durchmesser vor.")
}

stufen_gesamt <- endpunkt45 |>
  count(frassstufe_ord, name = "n") |>
  tidyr::complete(
    frassstufe_ord = levels(endpunkt45$frassstufe_ord),
    fill = list(n = 0)
  )

if (any(stufen_gesamt$n == 0)) {
  stop("Mindestens eine Fraßstufe kommt an Tag 45 überhaupt nicht vor.")
}


# 4. Hilfsfunktionen ---------------------------------------------------------

p_wert_lrt <- function(test) {
  spalte <- grep("Pr\\(", names(test), value = TRUE)
  if (length(spalte) == 0) return(NA_real_)
  as.numeric(test[[spalte[1]]][nrow(test)])
}

# Bei ordinalen Modellen liefert emmeans je nach Paketversion entweder bereits
# die fachlichen Bezeichnungen oder die internen Positionen 1 bis 4. Diese
# Funktion vereinheitlicht beides sicher zu Stufe 0 bis Stufe 3.
korrigiere_stufenlabels <- function(x) {
  x_text <- trimws(as.character(x))
  vorhandene_werte <- sort(unique(x_text))

  if (identical(vorhandene_werte, as.character(1:4))) {
    x_text <- c(
      "1" = "Stufe 0",
      "2" = "Stufe 1",
      "3" = "Stufe 2",
      "4" = "Stufe 3"
    )[x_text]
  } else if (identical(vorhandene_werte, as.character(0:3))) {
    x_text <- paste("Stufe", x_text)
  } else if (all(vorhandene_werte %in% paste("Stufe", 0:3))) {
    # Die Ausgabe trägt bereits die richtigen fachlichen Bezeichnungen.
    x_text <- x_text
  } else {
    stop(
      paste(
        "Unerwartete Kategorien aus emmeans:",
        paste(vorhandene_werte, collapse = ", ")
      )
    )
  }

  factor(
    x_text,
    levels = paste("Stufe", 0:3),
    ordered = TRUE
  )
}

fit_clmm_mit_warnungen <- function(formel, daten) {
  warnungen <- character()

  modell <- withCallingHandlers(
    tryCatch(
      ordinal::clmm(
        formel,
        data = daten,
        link = "logit",
        Hess = TRUE,
        nAGQ = 10,
        control = ordinal::clmm.control(
          maxIter = 200,
          gradTol = 1e-5,
          maxLineIter = 200,
          innerCtrl = "warnOnly"
        )
      ),
      error = function(e) e
    ),
    warning = function(w) {
      warnungen <<- c(warnungen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  list(
    modell = if (inherits(modell, "error")) NULL else modell,
    fehler = if (inherits(modell, "error")) conditionMessage(modell) else NULL,
    warnungen = unique(warnungen)
  )
}

clmm_diagnostik <- function(modell, warnungen) {
  zufalls_sd <- tryCatch(
    sqrt(as.numeric(ordinal::VarCorr(modell)[[1]])),
    error = function(e) NA_real_
  )

  max_gradient <- tryCatch({
    if (is.null(modell$gradient) || length(modell$gradient) == 0) {
      NA_real_
    } else {
      max(abs(modell$gradient))
    }
  }, error = function(e) NA_real_)

  data.frame(
    zufalls_sd_strauss = zufalls_sd,
    zufallsvarianz_nahe_null = !is.na(zufalls_sd) && zufalls_sd < 0.001,
    maximaler_gradient = max_gradient,
    anzahl_warnungen = length(warnungen),
    warnungen = if (length(warnungen) == 0) {
      "keine"
    } else {
      paste(warnungen, collapse = " | ")
    }
  )
}


# 5. Deskriptive Tabellen und Rohdatenabbildung -----------------------------

stufen_sorte <- endpunkt45 |>
  count(apfelsorte, frassstufe_ord, name = "n") |>
  group_by(apfelsorte) |>
  mutate(anteil = n / sum(n)) |>
  ungroup()

stufen_flaeche_sorte <- endpunkt45 |>
  count(flaeche_id, apfelsorte, frassstufe_ord, name = "n") |>
  group_by(flaeche_id, apfelsorte) |>
  mutate(anteil = n / sum(n)) |>
  ungroup()

write.csv2(
  stufen_gesamt,
  file.path(ausgabeordner, "01_Fraßstufen_gesamt.csv"),
  row.names = FALSE
)

write.csv2(
  stufen_sorte,
  file.path(ausgabeordner, "02_Fraßstufen_je_Sorte.csv"),
  row.names = FALSE
)

write.csv2(
  stufen_flaeche_sorte,
  file.path(ausgabeordner, "03_Fraßstufen_je_Flaeche_und_Sorte.csv"),
  row.names = FALSE
)

# Gemeinsame Gestaltung der beiden Fraßstufenabbildungen.
abb_frassstufen_breite_cm <- 15.5
abb_frassstufen_hoehe_cm <- 12 * abb_frassstufen_breite_cm / 19
frassstufen_datenhinweis <- "29. Juni 2026 (alle drei Flächen)."

frassstufen_legende <- scale_fill_manual(
  name = "Fraßstufe",
  values = farben_stufen,
  breaks = names(farben_stufen),
  labels = c(
    "Stufe 0\nkeine Benagung",
    "Stufe 1\nNaschfraß",
    "Stufe 2\nFraßstelle\n> 1-Cent-Münze",
    "Stufe 3\n> 1/4 des\nStammumfangs"
  ),
  guide = guide_legend(ncol = 1)
)

frassstufen_prozentachse <- scale_y_continuous(
  labels = function(x) paste0(round(100 * x), " %"),
  expand = expansion(mult = c(0, 0.08))
)

frassstufen_stichprobe <- stufen_sorte |>
  group_by(apfelsorte) |>
  summarise(n_reiser = sum(n), .groups = "drop")

frassstufen_n_label <- geom_text(
  data = frassstufen_stichprobe,
  aes(x = apfelsorte, y = 1.02, label = paste0("N = ", n_reiser)),
  inherit.aes = FALSE,
  vjust = 0,
  size = 3.1
)

# Die Farbkästchen bleiben auch bei mehrzeiligen Beschriftungen quadratisch.
frassstufen_kaestchengroesse <- grid::unit(0.35, "cm")
zeichne_legendenkaestchen <- function(data, params, size) {
  grid::rectGrob(
    width = frassstufen_kaestchengroesse,
    height = frassstufen_kaestchengroesse,
    gp = grid::gpar(fill = data$fill, col = NA)
  )
}

theme_frassstufen <- theme_minimal(base_size = 10) +
  theme(
    panel.grid.minor = element_blank(),
    text = element_text(colour = "black"),
    plot.title = element_text(size = 12, colour = "black"),
    plot.subtitle = element_text(colour = "black"),
    axis.title = element_text(size = 10, colour = "black"),
    axis.text = element_text(colour = "black"),
    axis.text.x = element_text(angle = 20, hjust = 1, colour = "black"),
    legend.position = "right",
    legend.title = element_text(colour = "black"),
    legend.text = element_text(size = 8, colour = "black"),
    legend.key.size = frassstufen_kaestchengroesse,
    legend.key.spacing.y = grid::unit(0.08, "cm")
  )

abb_roh <- ggplot(
  stufen_sorte,
  aes(x = apfelsorte, y = anteil, fill = frassstufe_ord)
) +
  geom_col(width = 0.80, key_glyph = zeichne_legendenkaestchen) +
  frassstufen_n_label +
  frassstufen_prozentachse +
  frassstufen_legende +
  labs(
    x = "Apfelsorte",
    y = "Beobachteter Anteil der Reiser",
    title = "Beobachtete Fraßstufen an Tag 45",
    subtitle = paste(
      frassstufen_datenhinweis,
      "Jeder Balken zeigt die Verteilung der Fraßstufen einer Sorte.",
      sep = "\n"
    )
  ) +
  theme_frassstufen

ggsave(
  file.path(ausgabeordner, "Abbildung_Fraßstufen_roh_Tag45.png"),
  abb_roh,
  width = abb_frassstufen_breite_cm,
  height = abb_frassstufen_hoehe_cm,
  units = "cm",
  dpi = 300,
  bg = "white"
)


# 6. Hauptanalyse: ordinales gemischtes Modell ------------------------------

formel_voll <-
  frassstufe_ord ~
    apfelsorte + flaeche_id + durchmesser_01cm +
    (1 | strauss_id)

formel_ohne_sorte <-
  frassstufe_ord ~
    flaeche_id + durchmesser_01cm +
    (1 | strauss_id)

fit_voll <- fit_clmm_mit_warnungen(formel_voll, endpunkt45)
fit_reduziert <- fit_clmm_mit_warnungen(formel_ohne_sorte, endpunkt45)

if (is.null(fit_voll$modell) || is.null(fit_reduziert$modell)) {
  fehlertext <- c(
    "Das ordinale gemischte Modell konnte nicht stabil geschätzt werden.",
    paste0("Vollständiges Modell: ", fit_voll$fehler),
    paste0("Reduziertes Modell: ", fit_reduziert$fehler),
    "Die deskriptiven Tabellen und die Rohdatenabbildung wurden trotzdem erstellt."
  )

  writeLines(
    fehlertext,
    file.path(ausgabeordner, "00_FEHLER_Ordinales_Modell.txt")
  )

  stop(paste(fehlertext, collapse = "\n"))
}

modell_stufe <- fit_voll$modell
modell_stufe_reduziert <- fit_reduziert$modell

test_sorte_stufe <- anova(modell_stufe_reduziert, modell_stufe)
diagnostik_stufe <- clmm_diagnostik(
  modell_stufe,
  c(fit_voll$warnungen, fit_reduziert$warnungen)
)

koeffizienten <- as.data.frame(coef(summary(modell_stufe)))
koeffizienten$term <- rownames(koeffizienten)
rownames(koeffizienten) <- NULL

names(koeffizienten)[1:4] <- c(
  "schaetzwert",
  "standardfehler",
  "z_wert",
  "p_wert"
)

koeffizienten <- koeffizienten |>
  mutate(
    term_typ = if_else(grepl("\\|", term), "Schwellenwert", "Effekt"),
    odds_ratio_hoehere_stufe = if_else(
      term_typ == "Effekt",
      exp(schaetzwert),
      NA_real_
    ),
    ci_unten = if_else(
      term_typ == "Effekt",
      exp(schaetzwert - 1.96 * standardfehler),
      NA_real_
    ),
    ci_oben = if_else(
      term_typ == "Effekt",
      exp(schaetzwert + 1.96 * standardfehler),
      NA_real_
    )
  ) |>
  select(
    term,
    term_typ,
    schaetzwert,
    standardfehler,
    z_wert,
    p_wert,
    odds_ratio_hoehere_stufe,
    ci_unten,
    ci_oben
  )

write.csv2(
  koeffizienten,
  file.path(ausgabeordner, "04_Ordinales_Modell_Koeffizienten.csv"),
  row.names = FALSE
)

write.csv2(
  diagnostik_stufe,
  file.path(ausgabeordner, "05_Ordinales_Modell_Diagnostik.csv"),
  row.names = FALSE
)

# Modelladjustierte Wahrscheinlichkeiten jeder Stufe je Sorte.
# Bei ordinalen Modellen muss die Fraßstufe als eigener Faktor in der
# emmeans-Formel stehen; andernfalls würden nur latente Mittelwerte erscheinen.
emm_stufen_prob <- emmeans(
  modell_stufe,
  ~ frassstufe_ord | apfelsorte,
  mode = "prob"
)

emm_stufen_prob_df <- as.data.frame(emm_stufen_prob)

emm_stufen_prob_df <- emm_stufen_prob_df |>
  mutate(
    frassstufe_ord = korrigiere_stufenlabels(frassstufe_ord)
  )

# Für jede Sorte müssen sich die vier modelladjustierten
# Stufenwahrscheinlichkeiten bis auf Rundungsfehler zu 1 addieren.
prob_spalte_pruefung <- intersect(
  c("prob", "response", "emmean"),
  names(emm_stufen_prob_df)
)[1]

if (length(prob_spalte_pruefung) == 0 || is.na(prob_spalte_pruefung)) {
  stop("Die modelladjustierten Stufenwahrscheinlichkeiten wurden nicht erkannt.")
}

wahrscheinlichkeitssummen <- emm_stufen_prob_df |>
  group_by(apfelsorte) |>
  summarise(
    summe = sum(.data[[prob_spalte_pruefung]]),
    .groups = "drop"
  )

if (any(abs(wahrscheinlichkeitssummen$summe - 1) > 1e-6)) {
  stop("Die vier Stufenwahrscheinlichkeiten ergeben nicht für jede Sorte 1.")
}

write.csv2(
  emm_stufen_prob_df,
  file.path(
    ausgabeordner,
    "06_Modelladjustierte_Wahrscheinlichkeiten_Fraßstufen.csv"
  ),
  row.names = FALSE
)

# Paarvergleiche auf der latenten ordinalen Skala. Positive Werte bedeuten,
# dass die zuerst genannte Sorte eher höhere Fraßstufen aufweist.
emm_latent <- emmeans(
  modell_stufe,
  ~ apfelsorte,
  mode = "latent"
)

paare_latent <- pairs(emm_latent, adjust = "tukey")
paare_latent_ausgabe <- summary(
  paare_latent,
  infer = c(TRUE, TRUE),
  level = 0.95,
  adjust = "tukey"
)
paare_latent_df <- as.data.frame(paare_latent_ausgabe)

write.csv2(
  paare_latent_df,
  file.path(
    ausgabeordner,
    "07_Tukey_Sortenvergleiche_ordinale_Skala.csv"
  ),
  row.names = FALSE
)

# Zusätzliche Darstellung derselben zehn Vergleiche als Odds Ratios.
# Das ordinale Modell verwendet eine Logit-Verknüpfung. Auf der unverändert
# skalierten latenten Skala ist estimate der Logarithmus des Odds Ratios
# für höhere statt niedrigere Fraßstufen der zuerst genannten Sorte.
# Der Faktor gilt für jede Stufengrenze, beispielsweise für Stufe 2/3
# gegenüber Stufe 0/1. Er ist kein Verhältnis der Fraßstufenzahlen.
#
# Die Konfidenzgrenzen wurden oben bereits nach Tukey angepasst.
# Erst danach werden Schätzwert und Grenzen exponentiert. SE und z-Wert
# gehören weiterhin zur Log-Odds-Skala; der p-Wert wird nicht neu berechnet.
paare_stufen_or_df <- paare_latent_df |>
  transmute(
    contrast = sub(" - ", " / ", as.character(contrast), fixed = TRUE),
    odds.ratio = exp(estimate),
    asymp.LCL = exp(asymp.LCL),
    asymp.UCL = exp(asymp.UCL),
    log_odds_ratio = estimate,
    SE_log_odds_ratio = SE,
    df,
    z.ratio,
    p.value
  )

datei_paare_stufen_or <- file.path(
  ausgabeordner,
  "12_Tukey_OddsRatios_hoehere_Frassstufen.csv"
)

write.csv2(
  paare_stufen_or_df,
  datei_paare_stufen_or,
  row.names = FALSE
)

capture.output(
  {
    cat("ORDINALES GEMISCHTES MODELL DER FRAßSTUFE\n")
    cat("=========================================\n\n")
    cat("Fraßstufen werden als geordnete Kategorien 0 < 1 < 2 < 3 behandelt.\n\n")
    cat("Vollständiges Modell:\n")
    print(summary(modell_stufe))
    cat("\nGlobaler Likelihood-Ratio-Test des Sorteneffekts:\n")
    print(test_sorte_stufe)
    cat("\nDiagnostik:\n")
    print(diagnostik_stufe)
    cat("\nModelladjustierte Wahrscheinlichkeiten der Fraßstufen:\n")
    print(emm_stufen_prob_df)
    cat("\nTukey-korrigierte Vergleiche auf der ordinalen Skala:\n")
    print(paare_latent_ausgabe)
    cat("\nDieselben Wald-z-Tests als Odds Ratios für höhere Fraßstufen:\n")
    cat("p-Werte und 95%-Konfidenzintervalle sind nach Tukey angepasst.\n")
    cat("Odds Ratio > 1: Die zuerst genannte Sorte hat höhere Chancen\n")
    cat("auf eine Stufe oberhalb statt unterhalb der jeweiligen Stufengrenze.\n")
    cat("Beispiel: Stufe 2/3 gegenüber Stufe 0/1.\n")
    cat("SE_log_odds_ratio und z.ratio beziehen sich auf die Log-Odds-Skala.\n")
    print(paare_stufen_or_df)
  },
  file = file.path(ausgabeordner, "08_Ordinales_Modell_Ausgabe.txt")
)


# 7. Abbildung der modelladjustierten Stufenwahrscheinlichkeiten ------------

prob_spalte <- intersect(
  c("prob", "response", "emmean"),
  names(emm_stufen_prob_df)
)[1]

if (length(prob_spalte) == 0 || is.na(prob_spalte)) {
  stop("Die modelladjustierten Stufenwahrscheinlichkeiten wurden nicht erkannt.")
}

plot_stufen <- emm_stufen_prob_df |>
  transmute(
    apfelsorte,
    frassstufe_ord,
    wahrscheinlichkeit = .data[[prob_spalte]]
  )

abb_adjustiert <- ggplot(
  plot_stufen,
  aes(
    x = apfelsorte,
    y = wahrscheinlichkeit,
    fill = frassstufe_ord
  )
) +
  geom_col(width = 0.80, key_glyph = zeichne_legendenkaestchen) +
  frassstufen_n_label +
  frassstufen_prozentachse +
  frassstufen_legende +
  labs(
    x = "Apfelsorte",
    y = "Modelladjustierte Wahrscheinlichkeit",
    title = "Modelladjustierte Fraßstufen an Tag 45",
    subtitle = paste(
      frassstufen_datenhinweis,
      "Das Modell berücksichtigt Fläche, Reiserdurchmesser und Strauß.",
      sep = "\n"
    )
  ) +
  theme_frassstufen

ggsave(
  file.path(ausgabeordner, "Abbildung_Fraßstufen_modelladjustiert_Tag45.png"),
  abb_adjustiert,
  width = abb_frassstufen_breite_cm,
  height = abb_frassstufen_hoehe_cm,
  units = "cm",
  dpi = 300,
  bg = "white"
)


# 8. Ergänzend: stärkere Stufe nur unter angenommenen Reisern ---------------

angenommene <- endpunkt45 |>
  filter(frassstufe_reiser > 0) |>
  mutate(
    starke_stufe = as.integer(frassstufe_reiser >= 2)
  ) |>
  droplevels()

fit_stark <- NULL
fit_stark_reduziert <- NULL
paare_stark_df <- NULL
warnungen_stark <- character()
fehler_stark <- NULL
datei_paare_stark <- file.path(
  ausgabeordner,
  "11_Explorativ_Tukey_Sortenvergleiche_angenommene_Reiser.csv"
)

if (
  nrow(angenommene) >= 40 &&
    sum(angenommene$starke_stufe) >= 10 &&
    sum(angenommene$starke_stufe == 0) >= 10
) {
  fit_stark <- withCallingHandlers(
    tryCatch(
      glmer(
        starke_stufe ~
          apfelsorte + flaeche_id + durchmesser_01cm +
          (1 | strauss_id),
        data = angenommene,
        family = binomial(link = "logit"),
        control = glmerControl(optimizer = "bobyqa")
      ),
      error = function(e) {
        fehler_stark <<- conditionMessage(e)
        NULL
      }
    ),
    warning = function(w) {
      warnungen_stark <<- c(warnungen_stark, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  fit_stark_reduziert <- tryCatch(
    glmer(
      starke_stufe ~
        flaeche_id + durchmesser_01cm +
        (1 | strauss_id),
      data = angenommene,
      family = binomial(link = "logit"),
      control = glmerControl(optimizer = "bobyqa")
    ),
    error = function(e) NULL
  )
}

if (!is.null(fit_stark) && !is.null(fit_stark_reduziert)) {
  test_sorte_stark <- anova(
    fit_stark_reduziert,
    fit_stark,
    test = "Chisq"
  )

  emm_stark <- emmeans(fit_stark, ~ apfelsorte, type = "response")

  write.csv2(
    as.data.frame(emm_stark),
    file.path(
      ausgabeordner,
      "09_Explorativ_Stufe2oder3_unter_angenommenen.csv"
    ),
    row.names = FALSE
  )

  # Alle paarweisen Sortenvergleiche aus dem bestehenden binomialen Modell.
  # Bei fünf vertretenen Sorten ergeben sich zehn Vergleiche. Getestet wird
  # auf der Logit-Skala (Wald-z-Test); der Export zeigt die Odds Ratios.
  # Ein Odds Ratio > 1 bedeutet für die zuerst genannte Sorte höhere Chancen
  # auf Stufe 2/3 statt Stufe 1 unter den bereits angenommenen Reisern.
  paare_stark <- pairs(emm_stark, adjust = "tukey")
  paare_stark_ausgabe <- summary(
    paare_stark,
    type = "response",
    infer = c(TRUE, TRUE),
    level = 0.95,
    adjust = "tukey"
  )
  paare_stark_df <- as.data.frame(paare_stark_ausgabe)

  write.csv2(
    paare_stark_df,
    datei_paare_stark,
    row.names = FALSE
  )

  capture.output(
    {
      cat("EXPLORATIVE ANALYSE NUR UNTER ANGENOMMENEN REISERN\n")
      cat("===================================================\n\n")
      cat("Zielgröße: Stufe 2 oder 3 gegenüber Stufe 1.\n")
      cat("Wegen der kleinen Stichprobe nur vorsichtig interpretieren.\n\n")
      print(summary(fit_stark))
      cat("\nGlobaler Test des Sorteneffekts:\n")
      print(test_sorte_stark)
      cat("\nSinguläres Modell:\n")
      print(isSingular(fit_stark, tol = 1e-4))
      cat("\nWarnungen:\n")
      print(unique(warnungen_stark))
      cat("\nModelladjustierte Wahrscheinlichkeiten:\n")
      print(emm_stark)
      cat("\nPaarweise Sortenvergleiche: Wald-z-Tests mit Tukey-Anpassung:\n")
      cat("p-Werte und 95%-Konfidenzintervalle sind nach Tukey angepasst.\n")
      cat("Odds Ratio > 1: Die zuerst genannte Sorte hat höhere Chancen\n")
      cat("auf Stufe 2/3 statt Stufe 1 unter den angenommenen Reisern.\n")
      print(paare_stark_ausgabe)
    },
    file = file.path(
      ausgabeordner,
      "10_Explorativ_Starke_Fraßstufe_Ausgabe.txt"
    )
  )
} else {
  # Bei einer nicht berechenbaren Teilanalyse darf keine ältere Tabelle der
  # Paarvergleiche im selben Ergebnisordner als aktuelles Ergebnis verbleiben.
  if (file.exists(datei_paare_stark)) {
    unlink(datei_paare_stark)
  }
  writeLines(
    c(
      "Die ergänzende binäre Analyse der stärkeren Fraßstufen konnte nicht",
      "stabil berechnet werden oder es lagen zu wenige Fälle vor.",
      paste0("Technischer Hinweis: ", fehler_stark)
    ),
    file.path(
      ausgabeordner,
      "10_Explorativ_Starke_Fraßstufe_Ausgabe.txt"
    )
  )
}


# 9. Verständliche Zusammenfassung -----------------------------------------

p_global <- p_wert_lrt(test_sorte_stufe)
seltene_stufen <- stufen_gesamt |>
  filter(n < 10)

zusammenfassung <- c(
  "ERGÄNZUNGSANALYSE: FRAßSTUFE AN TAG 45",
  "=========================================",
  "",
  paste0("Analysierte Reiser: ", nrow(endpunkt45)),
  paste0("Globaler p-Wert für Apfelsorte: ", signif(p_global, 4)),
  paste0(
    "Geschätzte Standardabweichung zwischen Sträußen: ",
    signif(diagnostik_stufe$zufalls_sd_strauss, 4)
  ),
  "",
  "Ein Odds Ratio über 1 in 04_Ordinales_Modell_Koeffizienten.csv bedeutet:",
  "Die betreffende Kategorie weist eher höhere Fraßstufen als die Referenz auf.",
  "",
  "PAARWEISE SORTENVERGLEICHE IM ORDINALEN MODELL",
  paste0("Anzahl paarweiser Sortenvergleiche: ", nrow(paare_stufen_or_df)),
  paste0("Odds Ratios und Konfidenzintervalle: ", basename(datei_paare_stufen_or)),
  "Wald-z-Tests mit Tukey-Anpassung der p-Werte und 95%-Konfidenzintervalle.",
  "Odds Ratio > 1 bedeutet für die zuerst genannte Sorte höhere Chancen",
  "auf eine höhere statt niedrigere Fraßstufe an jeder Stufengrenze.",
  "Die Datei 07 enthält dieselben Vergleiche auf der latenten Modellskala.",
  "Die bisherige Vergleichsrichtung bleibt erhalten.",
  "Bei umgekehrter Richtung: Kehrwert des Odds Ratios und der CI-Grenzen,",
  "wobei die bisherige obere zur neuen unteren Grenze wird und umgekehrt.",
  "Die p-Werte ändern sich durch die Umrechnung nicht.",
  "",
  "Wichtig:",
  paste(
    "Die ordinale Hauptanalyse nutzt alle vier Stufen gemeinsam.",
    "Die zusätzliche Analyse Stufe 2/3 gegenüber Stufe 1 betrachtet nur",
    "angenommene Reiser und ist wegen der kleineren Fallzahl explorativ."
  )
)

if (!is.null(paare_stark_df)) {
  zusammenfassung <- c(
    zusammenfassung,
    "",
    "TEILANALYSE NUR UNTER ANGENOMMENEN REISERN",
    paste0("Analysierte angenommene Reiser: ", nrow(angenommene)),
    paste0(
      "Globaler p-Wert für Apfelsorte in der Teilanalyse: ",
      signif(p_wert_lrt(test_sorte_stark), 4)
    ),
    paste0("Anzahl paarweiser Sortenvergleiche: ", nrow(paare_stark_df)),
    "Wald-z-Tests mit Tukey-Anpassung der p-Werte und 95%-Konfidenzintervalle.",
    paste0("Ergebnistabelle: ", basename(datei_paare_stark)),
    "Odds Ratio > 1 bedeutet für die zuerst genannte Sorte höhere Chancen",
    "auf Stufe 2/3 statt Stufe 1 unter den bereits angenommenen Reisern."
  )
}

if (nrow(seltene_stufen) > 0) {
  zusammenfassung <- c(
    zusammenfassung,
    "",
    "Mindestens eine Stufe kommt insgesamt weniger als zehnmal vor.",
    "Deshalb müssen das ordinale Modell und insbesondere Einzelvergleiche",
    "vorsichtig interpretiert werden.",
    paste(
      paste0(seltene_stufen$frassstufe_ord, ": n = ", seltene_stufen$n),
      collapse = "; "
    )
  )
}

if (isTRUE(diagnostik_stufe$zufallsvarianz_nahe_null)) {
  zusammenfassung <- c(
    zusammenfassung,
    "",
    "Der zufällige Straußeffekt wurde nahezu null geschätzt.",
    "Das ordinale Modell ist daher hinsichtlich der Straußvarianz singulär",
    "beziehungsweise am Rand der möglichen Parameterschätzungen."
  )
}

writeLines(
  zusammenfassung,
  file.path(ausgabeordner, "00_Zusammenfassung_Fraßstufe.txt")
)

capture.output(
  sessionInfo(),
  file = file.path(ausgabeordner, "R_SessionInfo_Fraßstufe.txt")
)

message("Fraßstufenanalyse abgeschlossen.")
message("Ergebnisse liegen in: ", ausgabeordner)
message("Beginne mit 00_Zusammenfassung_Fraßstufe.txt")
