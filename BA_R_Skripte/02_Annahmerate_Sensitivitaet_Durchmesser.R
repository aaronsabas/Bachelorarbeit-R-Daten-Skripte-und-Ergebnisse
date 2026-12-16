# ============================================================================
# Bachelorarbeit Aaron Sabas
# Ergänzungsanalyse 3: Sensitivität gegenüber dem Steckreiserdurchmesser
# ============================================================================
#
# Dieses Skript verändert NICHT die festgelegte Hauptanalyse. Das Hauptmodell
# verwendet weiterhin alle 300 Reiser und durchmesser_cm_analyse; die 11 durch
# Sortenmittelwerte ergänzten Durchmesser werden dort wie Messwerte behandelt.
#
# Zur Robustheitsprüfung werden drei Varianten verglichen:
#
# 1. Hauptmodell: alle 300 Reiser, Analyse-Durchmesser berücksichtigt.
# 2. Alle 300 Reiser, aber ohne Durchmesserterm.
# 3. Nur direkt gemessene Durchmesser; die 11 imputierten Reiser entfallen.
#
# Frage:
# Bleiben der globale Sorteneffekt und die modelladjustierten Annahmeraten
# unter diesen vertretbaren Varianten inhaltlich ähnlich?
#
# Die Exceldatei wird nicht verändert.
#
# START:
# 1. Dieses Skript in RStudio öffnen.
# 2. Oben im Skriptfenster auf "Source" klicken.
# 3. BA_Datensatz_R_Master_aktualisiert.xlsx auswählen.
# 4. Ergebnisse stehen anschließend im Ordner
#    R_Ergebnisse_Sensitivitaet_Durchmesser neben der Exceldatei.


# 1. Pakete -----------------------------------------------------------------

pakete <- c(
  "readxl",
  "dplyr",
  "ggplot2",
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
  library(lme4)
  library(emmeans)
})


# 2. Datei auswählen und Daten einlesen -------------------------------------

datei <- file.choose()

ausgabeordner <- file.path(
  dirname(datei),
  "R_Ergebnisse_Sensitivitaet_Durchmesser"
)
dir.create(ausgabeordner, showWarnings = FALSE, recursive = TRUE)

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
    durchmesser_cm_gemessen = as.numeric(durchmesser_cm_gemessen),
    durchmesser_cm_analyse = as.numeric(durchmesser_cm_analyse),
    durchmesser_status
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
    angenommen = as.integer(frassstufe_reiser > 0),
    durchmesser_analyse_01cm = durchmesser_cm_analyse / 0.1,
    durchmesser_gemessen_01cm = durchmesser_cm_gemessen / 0.1
  )


# 3. Automatische Datenprüfung ----------------------------------------------

if (nrow(endpunkt45) != 300 || n_distinct(endpunkt45$reiser_id) != 300) {
  stop("Tag 45 enthält nicht genau 300 eindeutige Reiser.")
}

if (any(is.na(endpunkt45$durchmesser_cm_analyse))) {
  stop("Nicht für alle 300 Reiser liegt ein Analyse-Durchmesser vor.")
}

n_imputiert <- sum(endpunkt45$durchmesser_status == "imputiert", na.rm = TRUE)
n_gemessen <- sum(!is.na(endpunkt45$durchmesser_cm_gemessen))

if (n_imputiert != 11 || n_gemessen != 289) {
  warning(
    paste0(
      "Erwartet wurden 11 imputierte und 289 gemessene Durchmesser. ",
      "Gefunden: ", n_imputiert, " imputiert und ", n_gemessen, " gemessen."
    )
  )
}


# 4. Hilfsfunktionen ---------------------------------------------------------

p_wert_lrt <- function(test) {
  spalte <- grep("Pr\\(", names(test), value = TRUE)
  if (length(spalte) == 0) return(NA_real_)
  as.numeric(test[[spalte[1]]][nrow(test)])
}

fit_variante <- function(
  daten,
  formel_voll,
  formel_reduziert,
  name
) {
  warnungen <- character()

  voll <- withCallingHandlers(
    glmer(
      formel_voll,
      data = daten,
      family = binomial(link = "logit"),
      control = glmerControl(optimizer = "bobyqa")
    ),
    warning = function(w) {
      warnungen <<- c(warnungen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  reduziert <- withCallingHandlers(
    glmer(
      formel_reduziert,
      data = daten,
      family = binomial(link = "logit"),
      control = glmerControl(optimizer = "bobyqa")
    ),
    warning = function(w) {
      warnungen <<- c(warnungen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  test <- anova(reduziert, voll, test = "Chisq")
  emm <- emmeans(voll, ~ apfelsorte, type = "response")
  paare <- pairs(emmeans(voll, ~ apfelsorte), adjust = "tukey")

  koef <- as.data.frame(coef(summary(voll)))
  koef$term <- rownames(koef)
  rownames(koef) <- NULL

  list(
    name = name,
    daten = daten,
    modell = voll,
    test = test,
    emm = emm,
    paare = paare,
    koeffizienten = koef,
    warnungen = unique(warnungen),
    singulaer = isSingular(voll, tol = 1e-4)
  )
}

emm_plotdaten <- function(ergebnis) {
  x <- as.data.frame(ergebnis$emm)

  schaetzspalte <- intersect(
    c("prob", "response", "rate", "emmean"),
    names(x)
  )[1]
  untergrenze <- intersect(c("asymp.LCL", "lower.CL"), names(x))[1]
  obergrenze <- intersect(c("asymp.UCL", "upper.CL"), names(x))[1]

  if (
    length(schaetzspalte) == 0 ||
      length(untergrenze) == 0 ||
      length(obergrenze) == 0
  ) {
    stop("Die emmeans-Ausgabe konnte nicht für die Abbildung gelesen werden.")
  }

  data.frame(
    modellvariante = ergebnis$name,
    apfelsorte = x$apfelsorte,
    wahrscheinlichkeit = x[[schaetzspalte]],
    ci_unten = x[[untergrenze]],
    ci_oben = x[[obergrenze]]
  )
}

elstar_kasseler <- function(ergebnis) {
  x <- as.data.frame(
    summary(
      ergebnis$paare,
      type = "response",
      infer = c(TRUE, TRUE)
    )
  )

  zeile <- grepl("Kasseler Renette", x$contrast, fixed = TRUE) &
    grepl("Elstar", x$contrast, fixed = TRUE)

  if (sum(zeile) != 1) {
    return(data.frame(
      odds_ratio_elstar_zu_kasseler = NA_real_,
      p_tukey_elstar_kasseler = NA_real_
    ))
  }

  z <- x[zeile, , drop = FALSE]
  or_spalte <- intersect(c("odds.ratio", "ratio"), names(z))[1]

  if (length(or_spalte) == 0) {
    return(data.frame(
      odds_ratio_elstar_zu_kasseler = NA_real_,
      p_tukey_elstar_kasseler = z$p.value
    ))
  }

  or <- z[[or_spalte]]
  kontrast <- as.character(z$contrast)

  # pairs() bildet bei der festgelegten Sortenreihenfolge normalerweise
  # Kasseler Renette / Elstar. Für die verständlichere Richtung Elstar /
  # Kasseler wird dieses Verhältnis gegebenenfalls umgedreht.
  if (startsWith(kontrast, "Kasseler Renette")) {
    or <- 1 / or
  }

  data.frame(
    odds_ratio_elstar_zu_kasseler = or,
    p_tukey_elstar_kasseler = z$p.value
  )
}


# 5. Drei vorab festgelegte Modellvarianten ---------------------------------

variante_1 <- fit_variante(
  daten = endpunkt45,
  formel_voll =
    angenommen ~
      apfelsorte + flaeche_id + durchmesser_analyse_01cm +
      (1 | strauss_id),
  formel_reduziert =
    angenommen ~
      flaeche_id + durchmesser_analyse_01cm +
      (1 | strauss_id),
  name = "Hauptmodell: alle 300, mit Analyse-Durchmesser"
)

variante_2 <- fit_variante(
  daten = endpunkt45,
  formel_voll =
    angenommen ~
      apfelsorte + flaeche_id +
      (1 | strauss_id),
  formel_reduziert =
    angenommen ~
      flaeche_id +
      (1 | strauss_id),
  name = "Alle 300, ohne Durchmesserterm"
)

endpunkt_gemessen <- endpunkt45 |>
  filter(!is.na(durchmesser_gemessen_01cm)) |>
  droplevels()

variante_3 <- fit_variante(
  daten = endpunkt_gemessen,
  formel_voll =
    angenommen ~
      apfelsorte + flaeche_id + durchmesser_gemessen_01cm +
      (1 | strauss_id),
  formel_reduziert =
    angenommen ~
      flaeche_id + durchmesser_gemessen_01cm +
      (1 | strauss_id),
  name = "Nur 289 gemessene Durchmesser"
)

varianten <- list(variante_1, variante_2, variante_3)


# 6. Vergleichstabellen -----------------------------------------------------

vergleich <- bind_rows(
  lapply(
    varianten,
    function(x) {
      ek <- elstar_kasseler(x)

      durchmesser_zeile <- grep(
        "^durchmesser_",
        rownames(coef(summary(x$modell)))
      )

      durchmesser_p <- if (length(durchmesser_zeile) == 1) {
        coef(summary(x$modell))[durchmesser_zeile, "Pr(>|z|)"]
      } else {
        NA_real_
      }

      data.frame(
        modellvariante = x$name,
        n_reiser = nrow(x$daten),
        globaler_p_wert_apfelsorte = p_wert_lrt(x$test),
        p_wert_durchmesser = durchmesser_p,
        odds_ratio_elstar_zu_kasseler =
          ek$odds_ratio_elstar_zu_kasseler,
        p_tukey_elstar_kasseler = ek$p_tukey_elstar_kasseler,
        singulaer = x$singulaer,
        warnungen = if (length(x$warnungen) == 0) {
          "keine"
        } else {
          paste(x$warnungen, collapse = " | ")
        }
      )
    }
  )
)

write.csv2(
  vergleich,
  file.path(ausgabeordner, "01_Vergleich_der_Modellvarianten.csv"),
  row.names = FALSE
)

for (i in seq_along(varianten)) {
  x <- varianten[[i]]
  nummer <- sprintf("%02d", i + 1)

  emm_df <- as.data.frame(x$emm)
  emm_df$modellvariante <- x$name

  paare_df <- as.data.frame(
    summary(x$paare, type = "response", infer = c(TRUE, TRUE))
  )
  paare_df$modellvariante <- x$name

  write.csv2(
    emm_df,
    file.path(
      ausgabeordner,
      paste0(nummer, "_Adjustierte_Annahmeraten_Variante_", i, ".csv")
    ),
    row.names = FALSE
  )

  write.csv2(
    paare_df,
    file.path(
      ausgabeordner,
      paste0(nummer, "_Tukey_Paarvergleiche_Variante_", i, ".csv")
    ),
    row.names = FALSE
  )

  capture.output(
    {
      cat("SENSITIVITÄTSANALYSE\n")
      cat("=====================\n\n")
      cat("Modellvariante:\n", x$name, "\n\n")
      cat("Anzahl Reiser:", nrow(x$daten), "\n\n")
      cat("Vollständiges Modell:\n")
      print(summary(x$modell))
      cat("\nGlobaler Test des Sorteneffekts:\n")
      print(x$test)
      cat("\nSinguläres Modell:\n")
      print(x$singulaer)
      cat("\nWarnungen:\n")
      print(x$warnungen)
      cat("\nModelladjustierte Annahmeraten:\n")
      print(x$emm)
      cat("\nTukey-korrigierte Paarvergleiche:\n")
      print(summary(x$paare, type = "response"))
    },
    file = file.path(
      ausgabeordner,
      paste0(nummer, "_Modell_Ausgabe_Variante_", i, ".txt")
    )
  )
}


# 7. Gemeinsame Abbildung ---------------------------------------------------

# Die ausführlichen Modellnamen bleiben in allen Ergebnistabellen unverändert.
# Für die Abbildung werden lediglich kürzere Bezeichnungen verwendet, damit
# die Legende vollständig lesbar bleibt.
plotdaten <- bind_rows(lapply(varianten, emm_plotdaten)) |>
  mutate(
    modellvariante_plot = recode(
      modellvariante,
      "Alle 300, ohne Durchmesserterm" =
        "300 Reiser, ohne Durchmesserterm",
      "Hauptmodell: alle 300, mit Analyse-Durchmesser" =
        "Hauptmodell: 300 Reiser, Analyse-Durchmesser",
      "Nur 289 gemessene Durchmesser" =
        "289 Reiser, nur gemessene Durchmesser"
    ),
    modellvariante_plot = factor(
      modellvariante_plot,
      levels = c(
        "300 Reiser, ohne Durchmesserterm",
        "Hauptmodell: 300 Reiser, Analyse-Durchmesser",
        "289 Reiser, nur gemessene Durchmesser"
      )
    ),
    apfelsorte = factor(apfelsorte, levels = sortenfolge)
  )

modellfarben <- c(
  "300 Reiser, ohne Durchmesserterm" = "#F8766D",
  "Hauptmodell: 300 Reiser, Analyse-Durchmesser" = "#00BA38",
  "289 Reiser, nur gemessene Durchmesser" = "#619CFF"
)

abb_vergleich <- ggplot(
  plotdaten,
  aes(
    x = apfelsorte,
    y = wahrscheinlichkeit,
    color = modellvariante_plot,
    group = modellvariante_plot
  )
) +
  geom_errorbar(
    aes(ymin = ci_unten, ymax = ci_oben),
    position = position_dodge(width = 0.45),
    width = 0.12,
    linewidth = 0.65
  ) +
  geom_point(
    position = position_dodge(width = 0.45),
    size = 2.8
  ) +
  scale_color_manual(values = modellfarben, drop = FALSE) +
  scale_y_continuous(
    labels = function(x) paste0(round(100 * x), " %"),
    limits = c(0, 0.52),
    breaks = seq(0, 0.5, by = 0.1),
    expand = expansion(mult = c(0, 0.015))
  ) +
  labs(
    x = "Apfelsorte",
    y = "Modelladjustierte Annahmewahrscheinlichkeit",
    color = "Modellvariante",
    title = "Sensitivitätsanalyse des Durchmessers",
    subtitle = "Punkte: Schätzung; Fehlerbalken: 95%-Konfidenzintervalle"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    text = element_text(colour = "black"),
    plot.title = element_text(colour = "black"),
    plot.subtitle = element_text(colour = "black"),
    axis.title = element_text(colour = "black"),
    axis.text = element_text(colour = "black"),
    axis.text.x = element_text(
      angle = 20,
      hjust = 1,
      vjust = 1,
      colour = "black"
    ),
    legend.position = "bottom",
    legend.direction = "vertical",
    legend.box = "vertical",
    legend.title = element_text(colour = "black"),
    legend.text = element_text(colour = "black"),
    plot.margin = margin(t = 12, r = 18, b = 18, l = 18)
  ) +
  guides(
    color = guide_legend(
      ncol = 1,
      byrow = TRUE,
      title.position = "top"
    )
  )

ggsave(
  file.path(
    ausgabeordner,
    "Abbildung_Vergleich_Durchmesser_Sensitivitaet.png"
  ),
  abb_vergleich,
  width = 24,
  height = 18,
  units = "cm",
  dpi = 300,
  bg = "white"
)


# 8. Verständliche Zusammenfassung -----------------------------------------

alle_global_gleich <-
  all(vergleich$globaler_p_wert_apfelsorte < 0.05) ||
  all(vergleich$globaler_p_wert_apfelsorte >= 0.05)

alle_elstar_kasseler_gleich <-
  all(vergleich$p_tukey_elstar_kasseler < 0.05) ||
  all(vergleich$p_tukey_elstar_kasseler >= 0.05)

zusammenfassung <- c(
  "SENSITIVITÄTSANALYSE DES STECKREISERDURCHMESSERS",
  "=================================================",
  "",
  paste0("Imputierte Analyse-Durchmesser: ", n_imputiert),
  paste0("Direkt gemessene Durchmesser: ", n_gemessen),
  "",
  "Das Hauptmodell bleibt die Variante mit allen 300 Reisern und",
  "durchmesser_cm_analyse. Die anderen Varianten sind Robustheitsprüfungen.",
  "",
  if (alle_global_gleich) {
    paste(
      "Die Signifikanzentscheidung des globalen Sorteneffekts ist in allen",
      "drei Modellvarianten gleich."
    )
  } else {
    paste(
      "Die Signifikanzentscheidung des globalen Sorteneffekts unterscheidet",
      "sich zwischen den Modellvarianten. Das Ergebnis ist daher gegenüber",
      "der Durchmesserbehandlung empfindlich und muss vorsichtig berichtet werden."
    )
  },
  "",
  if (alle_elstar_kasseler_gleich) {
    paste(
      "Auch die Tukey-korrigierte Signifikanzentscheidung für Elstar gegenüber",
      "Kasseler Renette ist in allen drei Varianten gleich."
    )
  } else {
    paste(
      "Die Tukey-korrigierte Entscheidung für Elstar gegenüber Kasseler",
      "Renette unterscheidet sich zwischen den Varianten."
    )
  },
  "",
  "Für die inhaltliche Bewertung zusätzlich die geschätzten Wahrscheinlichkeiten,",
  "Odds Ratios und Konfidenzintervalle vergleichen, nicht nur p < 0,05."
)

writeLines(
  zusammenfassung,
  file.path(ausgabeordner, "00_Zusammenfassung_Sensitivitaet.txt")
)

capture.output(
  sessionInfo(),
  file = file.path(ausgabeordner, "R_SessionInfo_Sensitivitaet.txt")
)

message("Sensitivitätsanalyse abgeschlossen.")
message("Ergebnisse liegen in: ", ausgabeordner)
message("Beginne mit 00_Zusammenfassung_Sensitivitaet.txt")
