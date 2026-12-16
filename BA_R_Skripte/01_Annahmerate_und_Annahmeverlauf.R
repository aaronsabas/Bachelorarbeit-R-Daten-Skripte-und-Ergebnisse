# ================================================================
# Bachelorarbeit Aaron Sabas
# Auswertung der Fraßprotokolle aus BA_Datensatz_R_Master_aktualisiert.xlsx
# ================================================================
#
# Vorgehen:
#   1. Gemeinsamer Endpunkt Tag 45: Annahme ja/nein (Hauptanalyse)
#   2. Alle Kontrolltermine: Annahmeverlauf, Kaplan-Meier und Cox-Modell
#   3. Fraßstufe und Fraßstellenzahl: eigenständige Ergänzungen
#
# Die Excel-Rohdaten werden nicht verändert. Alle Resultate werden im Ordner
# "R_Ergebnisse" neben der ausgewählten Exceldatei gespeichert. Ein vorhandener
# Ordner wird wiederverwendet. Gleichnamige Ergebnisdateien werden bei jedem
# Durchlauf überschrieben. Ergebnisse anderer Auswertungsskripte bleiben erhalten.
# Beide Cox-Modelle enthalten zusätzlich alle zehn paarweisen Sortenvergleiche
# mit Tukey-Anpassung und Hazard Ratios samt 95%-Konfidenzintervallen.
# Ergänzt am 12.11.2026: zusätzliche flache Verlaufsabbildung für Abschnitt 3.1.2.
# F1, F2 und F3 stehen darin nebeneinander; Ausgabeformat 15,5 x 6 cm.


# 1. Benötigte Pakete ------------------------------------------------------

pakete <- c(
  "readxl",
  "dplyr",
  "ggplot2",
  "lme4",
  "emmeans",
  "survival"
)

fehlende_pakete <- pakete[
  !vapply(pakete, requireNamespace, logical(1), quietly = TRUE)
]

if (length(fehlende_pakete) > 0) {
  install.packages(
    fehlende_pakete,
    repos = "https://cloud.r-project.org"
  )
}

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(emmeans)
  library(survival)
})


# 2. Datei auswählen und Tabellen einlesen --------------------------------

# Im Auswahlfenster die Datei
# "BA_Datensatz_R_Master_aktualisiert.xlsx" auswählen.
datei <- file.choose()

ausgabeordner <- file.path(dirname(datei), "R_Ergebnisse")
if (!dir.exists(ausgabeordner)) {
  if (!dir.create(ausgabeordner, showWarnings = FALSE, recursive = TRUE)) {
    stop("Der Ergebnisordner konnte nicht erstellt werden: ", ausgabeordner)
  }
}

message(
  "Ergebnisordner: ", ausgabeordner,
  ". Bereits vorhandene gleichnamige Ergebnisdateien werden überschrieben."
)

frass <- read_excel(datei, sheet = "05_Frass_long")
reiser <- read_excel(datei, sheet = "04_Reiser")
vegetation <- read_excel(datei, sheet = "06_Vegetation")
schadbonitur <- read_excel(datei, sheet = "08_Schadbonitur")

sortenfolge <- c(
  "Cox Orange",
  "Kasseler Renette",
  "Holsteiner Cox",
  "Edelborsdorfer",
  "Elstar"
)

# Exakte Sortenfarben aus dem Excel-Erfassungsprotokoll.
# Die Namen sichern die richtige Zuordnung auch dann, wenn R die Reihenfolge
# einer Auswertung verändert.
farben_sorten <- c(
  "Cox Orange" = "#156082",
  "Kasseler Renette" = "#E97132",
  "Holsteiner Cox" = "#196B24",
  "Edelborsdorfer" = "#0F9ED5",
  "Elstar" = "#A02B93"
)

# Exakte Fraßstufenfarben aus dem Excel-Erfassungsprotokoll.
farben_stufen <- c(
  "Stufe 0" = "#3A7D22",
  "Stufe 1" = "#8ED973",
  "Stufe 2" = "#F2AA84",
  "Stufe 3" = "#C04F15"
)

# Sämtliche Beschriftungen der ggplot-Abbildungen bleiben schwarz.
theme_schrift_schwarz <- theme(
  text = element_text(colour = "black"),
  plot.title = element_text(colour = "black"),
  plot.subtitle = element_text(colour = "black"),
  axis.title = element_text(colour = "black"),
  axis.text = element_text(colour = "black"),
  legend.title = element_text(colour = "black"),
  legend.text = element_text(colour = "black"),
  strip.text = element_text(colour = "black")
)

frass <- frass |>
  mutate(
    datum = as.Date(datum),
    apfelsorte = factor(apfelsorte, levels = sortenfolge),
    flaeche_id = factor(flaeche_id, levels = c("F1", "F2", "F3")),
    angenommen = frassstufe_reiser > 0
  )

reiser <- reiser |>
  mutate(
    apfelsorte = factor(apfelsorte, levels = sortenfolge),
    flaeche_id = factor(flaeche_id, levels = c("F1", "F2", "F3")),
    # Für alle 300 Reiser wird ausschließlich der Analysewert verwendet.
    # Die 11 aus Sortenmittelwerten ergänzten Werte werden in sämtlichen
    # Modellen genauso behandelt wie die direkt gemessenen Werte.
    durchmesser_cm_verwendet = durchmesser_cm_analyse
  )


# 3. Automatische Datenprüfung --------------------------------------------

if (nrow(frass) != 6700) {
  stop("Die Tabelle 05_Frass_long enthält nicht genau 6.700 Zeilen.")
}

if (n_distinct(frass$reiser_id) != 300) {
  stop("Es wurden nicht genau 300 eindeutige Reiser-IDs gefunden.")
}

if (
  nrow(reiser) != 300 ||
    any(is.na(reiser$durchmesser_cm_verwendet))
) {
  stop("Es liegen nicht für alle 300 Reiser verwendbare Durchmesserwerte vor.")
}

if (anyDuplicated(frass[c("reiser_id", "datum")]) > 0) {
  stop("Mindestens eine Kombination aus reiser_id und datum ist doppelt.")
}

if (any(frass$angenommen & is.na(frass$frasshoehe_klasse))) {
  stop("Bei mindestens einem angenommenen Reiser fehlt die Fraßhöhe.")
}

pruefung_kumulativ <- frass |>
  arrange(reiser_id, tage_seit_ausbringung) |>
  group_by(reiser_id) |>
  summarise(
    wert_sinkt = any(diff(anzahl_frassstellen_kumulativ) < 0),
    .groups = "drop"
  )

if (any(pruefung_kumulativ$wert_sinkt)) {
  stop("Bei mindestens einem Reiser sinkt die kumulative Fraßstellenzahl.")
}


# 4. Gemeinsamer Endpunkt Tag 45 ------------------------------------------

# Fläche 2 endete wegen der Mähung an Tag 45. Dieser Tag ist daher der letzte
# vollständig vergleichbare Endpunkt für alle drei Flächen.
endpunkt45 <- frass |>
  filter(tage_seit_ausbringung == 45) |>
  select(
    reiser_id,
    strauss_id,
    flaeche_id,
    reihe_id,
    apfelsorte,
    frassstufe_reiser,
    anzahl_frassstellen_kumulativ,
    angenommen
  ) |>
  left_join(
    reiser |>
      select(
        reiser_id,
        durchmesser_cm_verwendet
      ),
    by = "reiser_id"
  ) |>
  mutate(
    angenommen = as.integer(angenommen),
    # Der Modellkoeffizient ist dadurch pro 0,1 cm interpretierbar.
    durchmesser_01cm = durchmesser_cm_verwendet / 0.1
  )

if (nrow(endpunkt45) != 300 || n_distinct(endpunkt45$reiser_id) != 300) {
  stop("Der gemeinsame Endpunkt Tag 45 enthält nicht genau 300 Reiser.")
}


# 5. Deskriptive Annahmeraten ---------------------------------------------

binom_ci <- function(x, n) {
  binom.test(x, n)$conf.int
}

annahme_sorte <- endpunkt45 |>
  group_by(apfelsorte) |>
  summarise(
    n_reiser = n(),
    n_angenommen = sum(angenommen),
    annahmerate = mean(angenommen),
    .groups = "drop"
  ) |>
  rowwise() |>
  mutate(
    ci_unten = binom_ci(n_angenommen, n_reiser)[1],
    ci_oben = binom_ci(n_angenommen, n_reiser)[2]
  ) |>
  ungroup()

annahme_flaeche <- endpunkt45 |>
  group_by(flaeche_id) |>
  summarise(
    n_reiser = n(),
    n_angenommen = sum(angenommen),
    annahmerate = mean(angenommen),
    .groups = "drop"
  )

annahme_flaeche_sorte <- endpunkt45 |>
  group_by(flaeche_id, apfelsorte) |>
  summarise(
    n_reiser = n(),
    n_angenommen = sum(angenommen),
    annahmerate = mean(angenommen),
    .groups = "drop"
  )

write.csv2(
  annahme_sorte,
  file.path(ausgabeordner, "Tabelle_Annahmerate_Sorte_Tag45.csv"),
  row.names = FALSE
)

write.csv2(
  annahme_flaeche,
  file.path(ausgabeordner, "Tabelle_Annahmerate_Flaeche_Tag45.csv"),
  row.names = FALSE
)

write.csv2(
  annahme_flaeche_sorte,
  file.path(ausgabeordner, "Tabelle_Annahmerate_Flaeche_Sorte_Tag45.csv"),
  row.names = FALSE
)

# Abb. 6 und beide Varianten von Abb. 7 auf Textbreite der Bachelorarbeit.
abb_annahme_breite_cm <- 15.5
theme_annahme_titel <- theme(
  plot.title = element_text(size = 12),
  axis.title = element_text(size = 10)
)

abb_annahme <- ggplot(
  annahme_sorte,
  aes(x = apfelsorte, y = annahmerate, fill = apfelsorte)
) +
  geom_col(width = 0.72, show.legend = FALSE) +
  scale_fill_manual(values = farben_sorten) +
  geom_errorbar(
    aes(ymin = ci_unten, ymax = ci_oben),
    width = 0.16,
    linewidth = 0.6
  ) +
  geom_text(
    aes(
      y = ci_oben + 0.012,
      label = paste0(
        "N = ", n_reiser, "\n",
        formatC(annahmerate * 100, format = "f", digits = 1, decimal.mark = ","),
        " %"
      )
    ),
    vjust = 0,
    size = 3.1,
    lineheight = 1
  ) +
  coord_cartesian(
    ylim = c(0, min(1, max(annahme_sorte$ci_oben) + 0.11))
  ) +
  scale_y_continuous(
    labels = function(x) paste0(round(100 * x), " %"),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    x = "Apfelsorte",
    y = "Anteil angenommener Reiser",
    title = "Annahmerate der Steckreiser bis Tag 45",
    subtitle = paste(
      "29. Juni 2026 (alle drei Flächen). Annahme ab Naschfraß (Stufe 1).",
      "Fehlerbalken zeigen exakte 95%-Konfidenzintervalle.",
      sep = "\n"
    )
  ) +
  theme_minimal(base_size = 10) +
  theme(
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 20, hjust = 1, colour = "black")
  ) +
  theme_schrift_schwarz +
  theme_annahme_titel

ggsave(
  file.path(ausgabeordner, "Abbildung_Annahmerate_Sorte_Tag45.png"),
  abb_annahme,
  width = abb_annahme_breite_cm,
  height = 12 * abb_annahme_breite_cm / 19,
  units = "cm",
  dpi = 300,
  bg = "white"
)


# 6. Hauptmodell: binomiales GLMM -----------------------------------------

# Fläche wird als fester Effekt behandelt, da nur drei konkrete Flächen
# untersucht wurden. Der Strauß ist ein zufälliger Effekt, weil die fünf
# Sorten innerhalb desselben Straußes nicht als völlig unabhängig gelten.

modell_ohne_sorte <- glmer(
  angenommen ~ flaeche_id + durchmesser_01cm + (1 | strauss_id),
  data = endpunkt45,
  family = binomial,
  control = glmerControl(optimizer = "bobyqa")
)

modell_glmm <- glmer(
  angenommen ~ apfelsorte + flaeche_id + durchmesser_01cm +
    (1 | strauss_id),
  data = endpunkt45,
  family = binomial,
  control = glmerControl(optimizer = "bobyqa")
)

# Dieser Likelihood-Ratio-Test beantwortet die globale Frage, ob die Sorte
# das Modell gegenüber einem Modell ohne Sorte verbessert.
test_sorte_glmm <- anova(
  modell_ohne_sorte,
  modell_glmm,
  test = "Chisq"
)

emm_sorte <- emmeans(modell_glmm, ~ apfelsorte, type = "response")

paarvergleiche_sorte <- pairs(
  emmeans(modell_glmm, ~ apfelsorte),
  adjust = "tukey"
)

write.csv2(
  as.data.frame(emm_sorte),
  file.path(ausgabeordner, "Modell_adjustierte_Annahmeraten_Sorte.csv"),
  row.names = FALSE
)

write.csv2(
  as.data.frame(
    summary(
      paarvergleiche_sorte,
      type = "response",
      infer = c(TRUE, TRUE)
    )
  ),
  file.path(ausgabeordner, "Modell_Paarvergleiche_Sorten_Tukey.csv"),
  row.names = FALSE
)

capture.output(
  {
    cat("BINOMIALES GLMM: ANNAHME BIS TAG 45\n")
    cat("=====================================\n\n")
    cat("Vollständiges Modell:\n")
    print(summary(modell_glmm))
    cat("\nGlobaler Test des Sorteneffekts:\n")
    print(test_sorte_glmm)
    cat("\nIst das Modell singulär?\n")
    print(isSingular(modell_glmm, tol = 1e-4))
    cat("\nAdjustierte Annahmewahrscheinlichkeiten:\n")
    print(emm_sorte)
    cat("\nTukey-korrigierte Paarvergleiche:\n")
    print(summary(paarvergleiche_sorte, type = "response"))
  },
  file = file.path(ausgabeordner, "Modell_GLMM_Ausgabe.txt")
)


# 6a. Odds Ratios fuer Flaechen und Durchmesser ----------------------------

# Zusaetzliche Ausgabe aus dem bereits angepassten binomialen Hauptmodell.
# Es werden weder Daten veraendert noch Modelle neu geschaetzt.
# Jede Ratio vergleicht die zuerst genannte mit der zweiten Flaeche.
# Der Durchmessereffekt gilt fuer eine Zunahme um 0,1 cm.
# Fuer F2 gegen F3 wird beta_F2 - beta_F3 verwendet. Dessen Standardfehler
# beruecksichtigt auch die Kovarianz der beiden Koeffizienten:
# Var(beta_F2 - beta_F3) = Var(beta_F2) + Var(beta_F3) - 2 * Cov(beta_F2,beta_F3).
# Alle p-Werte stammen aus zweiseitigen Wald-z-Tests. Die p-Werte und die
# 95%-Wald-Konfidenzintervalle sind nicht fuer multiples Testen angepasst.
# local() haelt die Hilfsobjekte von den bisherigen Auswertungen getrennt.
local({
  beta <- lme4::fixef(modell_glmm)
  benoetigte_terme <- c(
    "flaeche_idF2", "flaeche_idF3", "durchmesser_01cm"
  )
  fehlende_terme <- setdiff(benoetigte_terme, names(beta))
  if (length(fehlende_terme) > 0L) {
    stop(
      "Fuer die zusaetzliche Odds-Ratio-Ausgabe fehlen Modellkoeffizienten: ",
      paste(fehlende_terme, collapse = ", ")
    )
  }

  v_beta <- as.matrix(stats::vcov(modell_glmm))
  v_beta <- v_beta[names(beta), names(beta), drop = FALSE]

  kontraste <- matrix(
    0,
    nrow = 4L,
    ncol = length(beta),
    dimnames = list(
      c("F2_vs_F1", "F3_vs_F1", "F2_vs_F3", "durchmesser_01cm"),
      names(beta)
    )
  )
  kontraste["F2_vs_F1", "flaeche_idF2"] <- 1
  kontraste["F3_vs_F1", "flaeche_idF3"] <- 1
  kontraste["F2_vs_F3", "flaeche_idF2"] <- 1
  kontraste["F2_vs_F3", "flaeche_idF3"] <- -1
  kontraste["durchmesser_01cm", "durchmesser_01cm"] <- 1

  log_or <- as.vector(kontraste %*% beta)
  var_log_or <- diag(kontraste %*% v_beta %*% t(kontraste))
  if (
    any(!is.finite(log_or)) ||
      any(!is.finite(var_log_or)) ||
      any(var_log_or <= 0)
  ) {
    stop("Die zusaetzlichen Odds Ratios haben keine gueltigen Schaetzungen.")
  }
  se_log_or <- sqrt(var_log_or)
  z_wert <- log_or / se_log_or
  z_grenze <- stats::qnorm(0.975)

  effekttabelle <- data.frame(
    term = rownames(kontraste),
    vergleich = c(
      "Fläche 2 gegenüber Fläche 1",
      "Fläche 3 gegenüber Fläche 1",
      "Fläche 2 gegenüber Fläche 3",
      "Reiserdurchmesser je Zunahme um 0,1 cm"
    ),
    odds_ratio = exp(log_or),
    ci_unten = exp(log_or - z_grenze * se_log_or),
    ci_oben = exp(log_or + z_grenze * se_log_or),
    log_odds_ratio = log_or,
    SE_log_odds_ratio = unname(se_log_or),
    z_wert = unname(z_wert),
    p_wert = 2 * stats::pnorm(-abs(z_wert)),
    konfidenzniveau = 0.95,
    ki_methode = "Wald",
    p_anpassung = "keine",
    ki_anpassung = "keine",
    stringsAsFactors = FALSE
  )

  # Ungerundete Modellwerte; CSV2 mit Semikolon und Dezimalkomma.
  write.csv2(
    effekttabelle,
    file.path(
      ausgabeordner,
      "Modell_GLMM_Flaechen_Durchmesser_OddsRatios.csv"
    ),
    row.names = FALSE
  )
})


# 7. Prüfen, ob der Sorteneffekt zwischen Flächen variiert ----------------

# Diese Interaktion ist wegen der begrenzten Stichprobe als ergänzende,
# vorsichtige Analyse zu behandeln.
modell_interaktion <- try(
  glmer(
    angenommen ~ apfelsorte * flaeche_id + durchmesser_01cm +
      (1 | strauss_id),
    data = endpunkt45,
    family = binomial,
    control = glmerControl(optimizer = "bobyqa")
  ),
  silent = TRUE
)

if (!inherits(modell_interaktion, "try-error")) {
  test_interaktion <- anova(
    modell_glmm,
    modell_interaktion,
    test = "Chisq"
  )

  emm_interaktion <- emmeans(
    modell_interaktion,
    ~ apfelsorte | flaeche_id,
    type = "response"
  )

  write.csv2(
    as.data.frame(emm_interaktion),
    file.path(ausgabeordner, "Modell_Annahmeraten_Sorte_je_Flaeche.csv"),
    row.names = FALSE
  )

  capture.output(
    {
      cat("INTERAKTION APFELSORTE × FLÄCHE\n")
      cat("===============================\n\n")
      print(summary(modell_interaktion))
      cat("\nVergleich mit dem Modell ohne Interaktion:\n")
      print(test_interaktion)
      cat("\nAdjustierte Annahmewahrscheinlichkeiten:\n")
      print(emm_interaktion)
    },
    file = file.path(ausgabeordner, "Modell_Interaktion_Ausgabe.txt")
  )
} else {
  writeLines(
    c(
      "Das Interaktionsmodell konnte nicht geschätzt werden.",
      "Die Hauptanalyse ohne Interaktion bleibt davon unberührt.",
      as.character(modell_interaktion)
    ),
    file.path(ausgabeordner, "Modell_Interaktion_Ausgabe.txt")
  )
}


# 8. Zeit bis zur ersten beobachteten Annahme -----------------------------

# Reiser ohne Fraß werden am jeweils letzten Kontrolltag rechtszensiert.
# Dadurch dürfen F1 und F3 bis Tag 56 genutzt werden, während F2 korrekt an
# Tag 45 endet.
erstfrass <- frass |>
  arrange(reiser_id, tage_seit_ausbringung) |>
  group_by(reiser_id) |>
  summarise(
    strauss_id = first(strauss_id),
    flaeche_id = first(flaeche_id),
    apfelsorte = first(apfelsorte),
    ereignis = as.integer(any(angenommen)),
    zeit = if (any(angenommen)) {
      min(tage_seit_ausbringung[angenommen])
    } else {
      max(tage_seit_ausbringung)
    },
    letzte_kontrolle = max(tage_seit_ausbringung),
    .groups = "drop"
  ) |>
  left_join(
    reiser |>
      select(
        reiser_id,
        durchmesser_cm_verwendet
      ),
    by = "reiser_id"
  ) |>
  mutate(durchmesser_01cm = durchmesser_cm_verwendet / 0.1)

write.csv2(
  erstfrass,
  file.path(ausgabeordner, "Datensatz_Zeit_bis_Erstfrass.csv"),
  row.names = FALSE
)

km_sorte <- survfit(
  Surv(zeit, ereignis) ~ apfelsorte,
  data = erstfrass
)

png(
  file.path(ausgabeordner, "Abbildung_Zeitverlauf_Erstannahme.png"),
  width = 1800,
  height = 1200,
  res = 180
)

par(
  fg = "black",
  col.axis = "black",
  col.lab = "black",
  col.main = "black"
)

plot(
  km_sorte,
  fun = "event",
  col = unname(farben_sorten),
  lwd = 2.5,
  mark.time = TRUE,
  xlab = "Tage seit Ausbringung",
  ylab = "Kumulativer Anteil erstmals angenommener Reiser",
  main = "Zeitlicher Verlauf der ersten Annahme",
  xlim = c(0, 56),
  ylim = c(0, 0.5)
)

legend(
  "topleft",
  legend = levels(erstfrass$apfelsorte),
  col = unname(farben_sorten),
  lwd = 2.5,
  bty = "n",
  cex = 0.85
)

dev.off()


# Cox-Modell 1: Sortenvergleich innerhalb desselben Straußes. Durch die
# Stratifizierung nach Strauß werden Fläche, Reihe und Vegetation des Straußes
# automatisch konstant gehalten. Diese Variablen können in diesem Modell daher
# nicht zusätzlich als eigene Effekte geschätzt werden.
cox_ohne_sorte <- coxph(
  Surv(zeit, ereignis) ~ durchmesser_01cm + strata(strauss_id),
  data = erstfrass,
  ties = "efron"
)

cox_sorte <- coxph(
  Surv(zeit, ereignis) ~ apfelsorte + durchmesser_01cm +
    strata(strauss_id),
  data = erstfrass,
  ties = "efron"
)

test_sorte_cox <- anova(cox_ohne_sorte, cox_sorte, test = "Chisq")
test_ph_cox <- cox.zph(cox_sorte)

# Cox-Modell 2: Ergänzende Schätzung der Flächenunterschiede. Die robuste
# Varianz berücksichtigt die Gruppierung der fünf Reiser in einem Strauß.
cox_flaeche <- coxph(
  Surv(zeit, ereignis) ~ apfelsorte + flaeche_id + durchmesser_01cm +
    cluster(strauss_id),
  data = erstfrass,
  ties = "efron",
  robust = TRUE
)

# Proportionalitätsannahme auch im ergänzenden Cox-Modell prüfen.
# cox.zph verwendet Schoenfeld-Residuen. Der zugehörige Standard-Score-Test
# übernimmt nicht die clusterrobuste Varianz des ergänzenden Cox-Modells.
test_ph_cox_flaeche <- cox.zph(cox_flaeche)

# Paarweise Sortenvergleiche für beide vorhandenen Cox-Modelle.
# emmeans verwendet die Koeffizienten und die Varianz-Kovarianz-Matrix des
# jeweiligen Modells. Beim ergänzenden Modell wird damit die robuste Varianz
# genutzt. Es wird für die Vergleiche kein zusätzliches Cox-Modell geschätzt.
# Die Tests erfolgen als Wald-z-Tests auf der Log-Hazard-Skala. Alle zehn
# Vergleiche eines Modells bilden gemeinsam die Familie für die Tukey-Anpassung.
# Erst danach werden die Schätzungen und Konfidenzgrenzen zu Hazard Ratios
# zurücktransformiert. Hazard Ratios sind keine Odds Ratios.
berechne_cox_paarvergleiche <- function(modell, daten) {
  emm_cox <- emmeans(
    modell,
    ~ apfelsorte,
    data = daten,
    vcov. = vcov(modell)
  )

  vergleiche_cox <- pairs(emm_cox, adjust = "tukey")

  log_vergleiche <- as.data.frame(
    summary(
      vergleiche_cox,
      type = "link",
      infer = c(TRUE, TRUE),
      level = 0.95,
      adjust = "tukey"
    )
  )

  if (nrow(log_vergleiche) != choose(length(sortenfolge), 2)) {
    stop("Die Cox-Auswertung enthält nicht alle zehn Sortenvergleiche.")
  }

  data.frame(
    contrast = sub(" - ", " / ", log_vergleiche$contrast, fixed = TRUE),
    hazard_ratio = exp(log_vergleiche$estimate),
    ci_unten = exp(log_vergleiche$asymp.LCL),
    ci_oben = exp(log_vergleiche$asymp.UCL),
    log_hazard_ratio = log_vergleiche$estimate,
    SE_log_hazard_ratio = log_vergleiche$SE,
    z.ratio = log_vergleiche$z.ratio,
    p.value = log_vergleiche$p.value
  )
}

cox_paarvergleiche_sorte <- berechne_cox_paarvergleiche(
  cox_sorte,
  erstfrass
)

cox_paarvergleiche_flaeche <- berechne_cox_paarvergleiche(
  cox_flaeche,
  erstfrass
)

# write.csv2 überschreibt vorhandene Dateien mit demselben Namen.
write.csv2(
  cox_paarvergleiche_sorte,
  file.path(ausgabeordner, "Modell_Cox_Paarvergleiche_Sorten_Tukey.csv"),
  row.names = FALSE
)

write.csv2(
  cox_paarvergleiche_flaeche,
  file.path(
    ausgabeordner,
    "Modell_Cox_Flaeche_Paarvergleiche_Sorten_Tukey.csv"
  ),
  row.names = FALSE
)

capture.output(
  {
    cat("ZEIT BIS ZUR ERSTEN BEOBACHTETEN ANNAHME\n")
    cat("========================================\n\n")
    cat("Stratifiziertes Cox-Modell für den Sorteneffekt:\n")
    print(summary(cox_sorte))
    cat("\nGlobaler Test des Sorteneffekts:\n")
    print(test_sorte_cox)
    cat("\nTest der Proportional-Hazards-Annahme:\n")
    print(test_ph_cox)
    cat("\nAlle zehn Sortenvergleiche im stratifizierten Cox-Modell:\n")
    print(cox_paarvergleiche_sorte, row.names = FALSE)
    cat("\nErgänzendes Cox-Modell mit Flächeneffekt:\n")
    print(summary(cox_flaeche))
    cat("\nTest der Proportional-Hazards-Annahme im ergänzenden Cox-Modell:\n")
    print(test_ph_cox_flaeche)
    cat("Hinweis: Der Standardtest von cox.zph ist nicht clusterrobust korrigiert.\n")
    cat("\nAlle zehn Sortenvergleiche im ergänzenden Cox-Modell:\n")
    print(cox_paarvergleiche_flaeche, row.names = FALSE)
    cat("\nHinweise zu den Paarvergleichen:\n")
    cat("Die Hazard Ratio vergleicht die erstgenannte mit der zweiten Sorte.\n")
    cat("Werte über 1 bedeuten eine höhere Hazard der ersten nachgewiesenen\n")
    cat("Annahme bei der erstgenannten Sorte, solange noch keine Annahme vorliegt.\n")
    cat("Die p-Werte und 95%-Konfidenzintervalle sind jeweils für alle zehn\n")
    cat("Sortenvergleiche eines Modells nach Tukey angepasst.\n")
    cat("Beim ergänzenden Modell beruhen die Vergleiche auf der robusten Varianz.\n")
  },
  file = file.path(ausgabeordner, "Modell_Cox_Ausgabe.txt"),
  append = FALSE
)


# 9. Deskriptiver Annahmeverlauf über sämtliche Kontrolltermine -----------

# Diese Auswertung nutzt alle 6.700 Beobachtungen. Die Kurven von F1 und F3
# laufen bis Tag 56; die Kurven von F2 enden aufgrund der Mähung an Tag 45.
annahmeverlauf <- frass |>
  group_by(
    flaeche_id,
    tage_seit_ausbringung,
    datum,
    apfelsorte
  ) |>
  summarise(
    n_reiser = n(),
    n_angenommen = sum(angenommen),
    annahmerate = mean(angenommen),
    .groups = "drop"
  )

write.csv2(
  annahmeverlauf,
  file.path(ausgabeordner, "Tabelle_Annahmeverlauf_alle_Termine.csv"),
  row.names = FALSE
)

annahmeverlauf_flaechen <- as_labeller(
  c(F1 = "Fläche 1", F2 = "Fläche 2", F3 = "Fläche 3")
)
annahmeverlauf_untertitel <- paste(
  "Je Sorte und Fläche 20 Reiser. Annahme ab Naschfraß (Stufe 1).",
  "Kontrollen bis Tag 56, auf Fläche 2 wegen der Mahd bis Tag 45.",
  sep = "\n"
)

abb_annahmeverlauf <- ggplot(
  annahmeverlauf,
  aes(
    x = tage_seit_ausbringung,
    y = annahmerate,
    color = apfelsorte,
    group = apfelsorte
  )
) +
  geom_step(linewidth = 0.85, direction = "hv") +
  geom_point(size = 1.35) +
  facet_wrap(~ flaeche_id, ncol = 1, labeller = annahmeverlauf_flaechen) +
  scale_x_continuous(
    limits = c(0, 56),
    breaks = c(0, 20, 40, 56)
  ) +
  scale_y_continuous(
    labels = function(x) paste0(round(100 * x), " %"),
    limits = c(0, 1)
  ) +
  scale_color_manual(values = farben_sorten) +
  labs(
    x = "Tage seit Ausbringung",
    y = "Anteil angenommener Reiser",
    color = "Apfelsorte",
    title = "Annahmeverlauf nach Apfelsorte und Fläche",
    subtitle = annahmeverlauf_untertitel
  ) +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank()) +
  theme_schrift_schwarz +
  theme_annahme_titel

ggsave(
  file.path(ausgabeordner, "Abbildung_Annahmeverlauf_alle_Termine.png"),
  abb_annahmeverlauf,
  width = abb_annahme_breite_cm,
  height = 24 * abb_annahme_breite_cm / 19,
  units = "cm",
  dpi = 300,
  bg = "white"
)

# Zusätzliche flache Verlaufsabbildung für Abschnitt 3.1.2 -----------------
#
# Dieselben Daten und dieselben 15 Sorten-Flächen-Kurven wie oben.
# Die drei Untersuchungsflächen stehen in einer Zeile. Die gemeinsame
# Prozentachse bleibt bei 0 bis 100 %. F2 endet weiterhin am letzten
# tatsächlichen Kontrolltermin (Tag 45); F1 und F3 reichen bis Tag 56.
# Die bestehenden Daten werden weder ergänzt noch neu berechnet.
#
# Die Grafik ist auf die Textbreite von 15,5 cm und eine Höhe von 6 cm
# abgestimmt. Die ursprüngliche hohe Abbildung bleibt zusätzlich erhalten.
abb_annahmeverlauf_flach <- ggplot(
  annahmeverlauf,
  aes(
    x = tage_seit_ausbringung,
    y = annahmerate,
    color = apfelsorte,
    group = apfelsorte
  )
) +
  geom_step(linewidth = 0.45, direction = "hv") +
  geom_point(size = 0.95, stroke = 0) +
  facet_wrap(
    ~ flaeche_id, nrow = 1, scales = "fixed",
    labeller = annahmeverlauf_flaechen
  ) +
  scale_x_continuous(
    limits = c(0, 56),
    breaks = c(0, 20, 40, 56),
    expand = expansion(add = c(1.75, 2.75))
  ) +
  scale_y_continuous(
    labels = function(x) paste0(round(100 * x), " %"),
    limits = c(0, 1),
    breaks = c(0, 0.25, 0.5, 0.75, 1),
    expand = expansion(add = c(0.035, 0.05))
  ) +
  scale_color_manual(
    values = farben_sorten,
    breaks = sortenfolge,
    limits = sortenfolge,
    drop = FALSE
  ) +
  labs(
    x = "Tage seit Ausbringung",
    y = "Anteil angenommener\nReiser",
    color = NULL,
    title = "Annahmeverlauf nach Apfelsorte und Fläche",
    subtitle = annahmeverlauf_untertitel
  ) +
  guides(color = guide_legend(nrow = 1, byrow = TRUE)) +
  theme_minimal(base_size = 8.5, base_family = "sans") +
  theme_schrift_schwarz +
  theme_annahme_titel +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "#E7E7E7", linewidth = 0.23),
    panel.spacing.x = grid::unit(0.45, "cm"),
    plot.title = element_text(margin = margin(b = 3)),
    plot.subtitle = element_text(size = 7.8, margin = margin(b = 4)),
    strip.text = element_text(size = 9, margin = margin(t = 0, b = 3)),
    axis.title.x = element_text(margin = margin(t = 5)),
    axis.title.y = element_text(margin = margin(r = 4)),
    axis.text = element_text(size = 7.8),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = element_blank(),
    legend.text = element_text(size = 7.7),
    legend.key.width = grid::unit(0.45, "cm"),
    legend.key.height = grid::unit(0.30, "cm"),
    legend.key.spacing.x = grid::unit(0.10, "cm"),
    legend.margin = margin(0, 0, 0, 0),
    legend.box.margin = margin(0, 0, 0, 0),
    legend.box.spacing = grid::unit(0.12, "cm"),
    plot.margin = margin(t = 4, r = 4, b = 2, l = 3)
  )

ggsave(
  filename = file.path(ausgabeordner, "Abbildung_Annahmeverlauf_flach.png"),
  plot = abb_annahmeverlauf_flach,
  width = abb_annahme_breite_cm,
  height = 6,
  units = "cm",
  dpi = 600,
  bg = "white"
)

# Ergänzende Endauswertung nur für F1 und F3. Sie ersetzt nicht den gemeinsamen
# Tag-45-Vergleich, weil F2 an Tag 56 nicht mehr beobachtet werden konnte.
annahme_tag56_f1_f3 <- frass |>
  filter(
    tage_seit_ausbringung == 56,
    flaeche_id %in% c("F1", "F3")
  ) |>
  group_by(flaeche_id, apfelsorte) |>
  summarise(
    n_reiser = n(),
    n_angenommen = sum(angenommen),
    annahmerate = mean(angenommen),
    .groups = "drop"
  )

write.csv2(
  annahme_tag56_f1_f3,
  file.path(ausgabeordner, "Tabelle_Annahmerate_F1_F3_Tag56.csv"),
  row.names = FALSE
)


# 10. Fraßstufen und Fraßstellenzahl: eigenständige Ergänzungen -----------

stufen_tabelle <- endpunkt45 |>
  count(apfelsorte, frassstufe_reiser, name = "n") |>
  group_by(apfelsorte) |>
  mutate(anteil = n / sum(n)) |>
  ungroup()

frassstellen_positive_reiser <- endpunkt45 |>
  filter(anzahl_frassstellen_kumulativ > 0) |>
  group_by(apfelsorte) |>
  summarise(
    n_positive_reiser = n(),
    median_frassstellen = median(anzahl_frassstellen_kumulativ),
    q1_frassstellen = quantile(anzahl_frassstellen_kumulativ, 0.25),
    q3_frassstellen = quantile(anzahl_frassstellen_kumulativ, 0.75),
    maximum_frassstellen = max(anzahl_frassstellen_kumulativ),
    .groups = "drop"
  )

write.csv2(
  stufen_tabelle,
  file.path(ausgabeordner, "Tabelle_Frassstufen_Sorte_Tag45.csv"),
  row.names = FALSE
)

write.csv2(
  frassstellen_positive_reiser,
  file.path(ausgabeordner, "Tabelle_Frassstellen_positive_Reiser_Tag45.csv"),
  row.names = FALSE
)

abb_stufen <- stufen_tabelle |>
  mutate(
    frassstufe_reiser = factor(
      frassstufe_reiser,
      levels = 0:3,
      labels = c("Stufe 0", "Stufe 1", "Stufe 2", "Stufe 3")
    )
  ) |>
  ggplot(
    aes(x = apfelsorte, y = anteil, fill = frassstufe_reiser)
  ) +
  geom_col(width = 0.72) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), " %")) +
  scale_fill_manual(
    values = farben_stufen
  ) +
  labs(
    x = "Apfelsorte",
    y = "Anteil der Reiser",
    fill = "Fraßstufe",
    title = "Verteilung der Fraßstufen an Tag 45"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 20, hjust = 1, colour = "black")
  ) +
  theme_schrift_schwarz

ggsave(
  file.path(ausgabeordner, "Abbildung_Frassstufen_Sorte_Tag45.png"),
  abb_stufen,
  width = 19,
  height = 12,
  units = "cm",
  dpi = 300
)


# 10a. Fraßstufe und Fraßstellenzahl über alle Termine --------------------

# Die Fraßstellenzahl ist kumulativ. Deshalb wird zusätzlich berechnet, wie
# viele neue Fraßstellen seit der vorherigen Kontrolle hinzugekommen sind.
# Fraßstufe und Fraßstellenzahl bleiben zwei getrennte Größen: Eine Stufe 3
# bei zwei Fraßstellen bedeutet nicht, dass beide Fraßstellen Stufe 3 haben.
frass_intervalle <- frass |>
  arrange(reiser_id, tage_seit_ausbringung) |>
  group_by(reiser_id) |>
  mutate(
    intervall_tage = tage_seit_ausbringung -
      lag(tage_seit_ausbringung, default = 0),
    anzahl_frassstellen_neu = anzahl_frassstellen_kumulativ -
      lag(anzahl_frassstellen_kumulativ, default = 0),
    mindestens_frassstufe_2 = frassstufe_reiser >= 2,
    frassstufe_3 = frassstufe_reiser == 3
  ) |>
  ungroup() |>
  left_join(
    reiser |>
      select(reiser_id, durchmesser_cm_verwendet),
    by = "reiser_id"
  )

if (
  any(frass_intervalle$intervall_tage <= 0) ||
    any(frass_intervalle$anzahl_frassstellen_neu < 0)
) {
  stop("Die Intervall- oder Differenzberechnung der Fraßstellen ist fehlerhaft.")
}

write.csv2(
  frass_intervalle,
  file.path(ausgabeordner, "Datensatz_Frassintensitaet_alle_Termine.csv"),
  row.names = FALSE
)

frassstellen_verlauf <- frass_intervalle |>
  group_by(
    flaeche_id,
    tage_seit_ausbringung,
    datum,
    apfelsorte
  ) |>
  summarise(
    n_reiser = n(),
    frassstellen_kumulativ_mittel =
      mean(anzahl_frassstellen_kumulativ),
    frassstellen_kumulativ_median =
      median(anzahl_frassstellen_kumulativ),
    frassstellen_neu_summe = sum(anzahl_frassstellen_neu),
    reiser_tage = sum(intervall_tage),
    frassstellen_neu_je_100_reisertage =
      100 * frassstellen_neu_summe / reiser_tage,
    .groups = "drop"
  )

frassstufen_verlauf <- frass_intervalle |>
  group_by(
    flaeche_id,
    tage_seit_ausbringung,
    datum,
    apfelsorte
  ) |>
  summarise(
    n_reiser = n(),
    anteil_stufe_0 = mean(frassstufe_reiser == 0),
    anteil_stufe_1 = mean(frassstufe_reiser == 1),
    anteil_stufe_2 = mean(frassstufe_reiser == 2),
    anteil_stufe_3 = mean(frassstufe_reiser == 3),
    anteil_mindestens_stufe_2 = mean(mindestens_frassstufe_2),
    .groups = "drop"
  )

write.csv2(
  frassstellen_verlauf,
  file.path(ausgabeordner, "Tabelle_Frassstellenverlauf_alle_Termine.csv"),
  row.names = FALSE
)

write.csv2(
  frassstufen_verlauf,
  file.path(ausgabeordner, "Tabelle_Frassstufenverlauf_alle_Termine.csv"),
  row.names = FALSE
)

abb_frassstellenverlauf <- ggplot(
  frassstellen_verlauf,
  aes(
    x = tage_seit_ausbringung,
    y = frassstellen_kumulativ_mittel,
    color = apfelsorte,
    group = apfelsorte
  )
) +
  geom_step(linewidth = 0.85, direction = "hv") +
  geom_point(size = 1.35) +
  facet_wrap(~ flaeche_id, ncol = 1, scales = "free_y") +
  scale_color_manual(values = farben_sorten) +
  labs(
    x = "Tage seit Ausbringung",
    y = "Mittlere kumulative Fraßstellenzahl je Reiser",
    color = "Apfelsorte",
    title = "Verlauf der kumulativen Fraßstellenzahl",
    subtitle = "F1 und F3 bis Tag 56; F2 bis Tag 45"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank()) +
  theme_schrift_schwarz

ggsave(
  file.path(ausgabeordner, "Abbildung_Frassstellenverlauf_alle_Termine.png"),
  abb_frassstellenverlauf,
  width = 19,
  height = 24,
  units = "cm",
  dpi = 300
)

abb_starke_stufen <- ggplot(
  frassstufen_verlauf,
  aes(
    x = tage_seit_ausbringung,
    y = anteil_mindestens_stufe_2,
    color = apfelsorte,
    group = apfelsorte
  )
) +
  geom_step(linewidth = 0.85, direction = "hv") +
  geom_point(size = 1.35) +
  facet_wrap(~ flaeche_id, ncol = 1) +
  scale_y_continuous(
    labels = function(x) paste0(round(100 * x), " %"),
    limits = c(0, 1)
  ) +
  scale_color_manual(values = farben_sorten) +
  labs(
    x = "Tage seit Ausbringung",
    y = "Anteil der Reiser mit Fraßstufe 2 oder 3",
    color = "Apfelsorte",
    title = "Verlauf stärkerer Fraßstufen",
    subtitle = "Deskriptive Ergänzung; Fraßstufe wird nicht als Anzahl interpretiert"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank()) +
  theme_schrift_schwarz

ggsave(
  file.path(ausgabeordner, "Abbildung_Frassstufen_ab2_alle_Termine.png"),
  abb_starke_stufen,
  width = 19,
  height = 24,
  units = "cm",
  dpi = 300
)


# 11. Vegetation und Schadbonitur für spätere Zusatzmodelle verbinden ------

schaden_strauss <- schadbonitur |>
  group_by(strauss_id) |>
  summarise(
    kulturpflanzen_n = n(),
    kultur_geschaedigt_n = sum(schadstufe > 0, na.rm = TRUE),
    kultur_geschaedigt_anteil = mean(schadstufe > 0, na.rm = TRUE),
    kultur_max_schadstufe = max(schadstufe, na.rm = TRUE),
    kultur_frassstellen_summe = sum(anzahl_frassstellen, na.rm = TRUE),
    .groups = "drop"
  )

analyse45_mit_umwelt <- endpunkt45 |>
  left_join(
    vegetation |>
      select(
        strauss_id,
        deckung_baumschicht_prozent,
        deckung_gras_prozent,
        deckung_kraeuter_straeucher_prozent,
        totholz_prozent,
        kein_bewuchs_prozent,
        entfernung_schlagabraumwall_m
      ),
    by = "strauss_id"
  ) |>
  left_join(schaden_strauss, by = "strauss_id")

write.csv2(
  analyse45_mit_umwelt,
  file.path(ausgabeordner, "Datensatz_Tag45_mit_Umweltvariablen.csv"),
  row.names = FALSE
)

# WICHTIG: Gras, Kräuter/Sträucher, Totholz und kein Bewuchs ergeben zusammen
# ungefähr 100 %. Deshalb dürfen diese vier Variablen nicht gleichzeitig in
# dasselbe Modell aufgenommen werden. Für ein Umweltmodell vorher fachlich nur
# ein bis zwei Variablen festlegen und mit dem Statistiker abstimmen.
#
# Beispiel, zunächst NICHT als Hauptmodell verwenden:
# modell_umwelt <- glmer(
#   angenommen ~ apfelsorte + flaeche_id + durchmesser_01cm +
#     deckung_gras_prozent + kultur_geschaedigt_anteil +
#     (1 | strauss_id),
#   data = analyse45_mit_umwelt,
#   family = binomial
# )


# 12. Reproduzierbarkeit ---------------------------------------------------

capture.output(
  sessionInfo(),
  file = file.path(ausgabeordner, "R_SessionInfo.txt")
)

message(
  "Auswertung abgeschlossen. Die Tabellen, Abbildungen und Modellausgaben ",
  "wurden gespeichert; gleichnamige Dateien wurden überschrieben. Ordner: ",
  ausgabeordner
)
