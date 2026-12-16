# ============================================================================
# Bachelorarbeit Aaron Sabas
# Ergänzungsanalyse 1: Anzahl der Fraßstellen an Tag 45
# Korrigierte Version: 30.08.2026
# ============================================================================
#
# Dieses Skript beantwortet zwei voneinander getrennte Fragen:
#
# A) Gesamte Fraßstellenzahl bei allen 300 Reisern einschließlich der Nullen:
#    Welche Sorten weisen insgesamt mehr Fraßstellen je ausgebrachtem Reiser auf?
#    Dieses Ergebnis enthält sowohl die Annahme als auch die Fraßintensität.
#
# B) Fraßstellenzahl nur bei bereits angenommenen Reisern:
#    Gibt es unter den angenommenen Reisern Unterschiede in der Anzahl der
#    Fraßstellen? Diese Teilanalyse ist wegen der kleineren Stichprobe
#    ausdrücklich ergänzend/explorativ.
#
# Die 11 durch Sortenmittelwerte ergänzten Durchmesser werden über
# durchmesser_cm_analyse wie vereinbart genauso wie Messwerte verwendet.
# Die Exceldatei wird nicht verändert.
#
# START:
# 1. Dieses Skript in RStudio öffnen.
# 2. Oben im Skriptfenster auf "Source" klicken.
# 3. BA_Datensatz_R_Master_aktualisiert.xlsx auswählen.
# 4. Ergebnisse stehen anschließend im Ordner
#    R_Ergebnisse_Frassstellenzahl_Tag45_korrigiert neben der Exceldatei.
#
# KORREKTUREN GEGENÜBER DER ERSTEN VERSION:
# - Die Wahl zwischen Poisson und Negativ-Binomial erfolgt konsistent anhand
#   des AIC unter den konvergierten Modellen. Verbessert das komplexere
#   Negativ-Binomial-Modell den AIC nicht um mindestens 2 Punkte, bleibt das
#   einfachere Poisson-Modell ausgewählt.
# - Bei der Analyse nur angenommener Reiser werden mit component = "cmean"
#   die Mittelwerte der tatsächlich nullgestutzten Verteilung berechnet.
#   Diese erwarteten Fraßstellenzahlen können daher nicht kleiner als 1 sein.


# 1. Pakete -----------------------------------------------------------------

pakete <- c(
  "readxl",
  "dplyr",
  "ggplot2",
  "glmmTMB",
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
  library(glmmTMB)
  library(emmeans)
})


# 2. Datei auswählen und Daten einlesen -------------------------------------

datei <- file.choose()

ausgabeordner <- file.path(
  dirname(datei),
  "R_Ergebnisse_Frassstellenzahl_Tag45_korrigiert"
)
dir.create(ausgabeordner, showWarnings = FALSE, recursive = TRUE)

# Alle Excelspalten werden zunächst als Text eingelesen. Dadurch entstehen
# keine readxl-Warnungen wegen der gemischten Dokumentationsspalte
# korrektur_hinweis. Benötigte Zahlenspalten werden anschließend gezielt
# umgewandelt.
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

# Exakte Sortenfarben aus dem Excel-Erfassungsprotokoll.
sortenfarben_excel <- c(
  "Cox Orange" = "#156082",
  "Kasseler Renette" = "#E97132",
  "Holsteiner Cox" = "#196B24",
  "Edelborsdorfer" = "#0F9ED5",
  "Elstar" = "#A02B93"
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

frass <- frass |>
  mutate(
    tage_seit_ausbringung = as.numeric(tage_seit_ausbringung),
    frassstufe_reiser = as.integer(frassstufe_reiser),
    anzahl_frassstellen_kumulativ = as.integer(
      anzahl_frassstellen_kumulativ
    ),
    apfelsorte = factor(apfelsorte, levels = sortenfolge),
    flaeche_id = factor(flaeche_id, levels = c("F1", "F2", "F3"))
  )

reiser <- reiser |>
  transmute(
    reiser_id,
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
    frassstufe_reiser,
    anzahl_frassstellen_kumulativ
  ) |>
  left_join(reiser, by = "reiser_id") |>
  mutate(
    durchmesser_01cm = durchmesser_cm_analyse / 0.1,
    angenommen = frassstufe_reiser > 0
  )


# 3. Automatische Datenprüfung ----------------------------------------------

if (nrow(endpunkt45) != 300 || n_distinct(endpunkt45$reiser_id) != 300) {
  stop("Tag 45 enthält nicht genau 300 eindeutige Reiser.")
}

if (any(is.na(endpunkt45$anzahl_frassstellen_kumulativ))) {
  stop("An Tag 45 fehlt mindestens eine kumulative Fraßstellenzahl.")
}

if (any(endpunkt45$anzahl_frassstellen_kumulativ < 0)) {
  stop("Mindestens eine Fraßstellenzahl ist negativ.")
}

if (any(is.na(endpunkt45$durchmesser_cm_analyse))) {
  stop("Nicht für alle 300 Reiser liegt ein Analyse-Durchmesser vor.")
}

if (
  any(
    endpunkt45$frassstufe_reiser == 0 &
      endpunkt45$anzahl_frassstellen_kumulativ > 0
  )
) {
  stop("Widerspruch: Fraßstufe 0 bei gleichzeitig positiver Fraßstellenzahl.")
}


# 4. Hilfsfunktionen ---------------------------------------------------------

modell_konvergiert <- function(modell) {
  isTRUE(modell$fit$convergence == 0) &&
    isTRUE(modell$sdr$pdHess) &&
    all(is.finite(fixef(modell)$cond))
}

dispersion_pearson <- function(modell) {
  rp <- residuals(modell, type = "pearson")
  rdf <- df.residual(modell)

  if (is.null(rdf) || is.na(rdf) || rdf <= 0) {
    return(NA_real_)
  }

  sum(rp^2, na.rm = TRUE) / rdf
}

p_wert_lrt <- function(test) {
  spalte <- grep("Pr\\(", names(test), value = TRUE)
  if (length(spalte) == 0) return(NA_real_)
  as.numeric(test[[spalte[1]]][nrow(test)])
}

# Ein komplexeres Modell wird nur dann bevorzugt, wenn sein AIC mindestens
# 2 Punkte niedriger ist. Bei kleineren Unterschieden bleibt das einfachere
# Modell ausgewählt.
aic_schwelle <- 2

emm_zu_plotdaten <- function(emm_objekt, analyse_name) {
  x <- as.data.frame(emm_objekt)

  schaetzspalte <- intersect(
    c("response", "rate", "prob", "emmean"),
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
    apfelsorte = x$apfelsorte,
    schaetzung = x[[schaetzspalte]],
    ci_unten = x[[untergrenze]],
    ci_oben = x[[obergrenze]],
    analyse = analyse_name
  )
}


# 5. Deskriptive Übersicht --------------------------------------------------

deskriptiv_alle <- endpunkt45 |>
  group_by(apfelsorte) |>
  summarise(
    n_reiser = n(),
    n_ohne_frassstelle = sum(anzahl_frassstellen_kumulativ == 0),
    anteil_null = mean(anzahl_frassstellen_kumulativ == 0),
    mittelwert = mean(anzahl_frassstellen_kumulativ),
    varianz = var(anzahl_frassstellen_kumulativ),
    median = median(anzahl_frassstellen_kumulativ),
    q1 = quantile(anzahl_frassstellen_kumulativ, 0.25),
    q3 = quantile(anzahl_frassstellen_kumulativ, 0.75),
    maximum = max(anzahl_frassstellen_kumulativ),
    .groups = "drop"
  )

positive_reiser <- endpunkt45 |>
  filter(anzahl_frassstellen_kumulativ > 0) |>
  droplevels()

deskriptiv_positiv <- positive_reiser |>
  group_by(apfelsorte) |>
  summarise(
    n_angenommene_reiser = n(),
    mittelwert = mean(anzahl_frassstellen_kumulativ),
    varianz = var(anzahl_frassstellen_kumulativ),
    median = median(anzahl_frassstellen_kumulativ),
    q1 = quantile(anzahl_frassstellen_kumulativ, 0.25),
    q3 = quantile(anzahl_frassstellen_kumulativ, 0.75),
    maximum = max(anzahl_frassstellen_kumulativ),
    .groups = "drop"
  )

write.csv2(
  deskriptiv_alle,
  file.path(ausgabeordner, "01_Deskriptiv_alle_Reiser.csv"),
  row.names = FALSE
)

write.csv2(
  deskriptiv_positiv,
  file.path(ausgabeordner, "02_Deskriptiv_nur_angenommene_Reiser.csv"),
  row.names = FALSE
)


# 6. Teil A: Fraßstellenzahl bei allen 300 Reisern --------------------------

formel_voll <-
  anzahl_frassstellen_kumulativ ~
    apfelsorte + flaeche_id + durchmesser_01cm +
    (1 | strauss_id)

formel_ohne_sorte <-
  anzahl_frassstellen_kumulativ ~
    flaeche_id + durchmesser_01cm +
    (1 | strauss_id)

modell_poisson <- glmmTMB(
  formel_voll,
  data = endpunkt45,
  family = poisson(link = "log")
)

modell_nb <- glmmTMB(
  formel_voll,
  data = endpunkt45,
  family = nbinom2(link = "log")
)

vergleich_alle <- data.frame(
  modell = c("Poisson", "Negativ-Binomial"),
  AIC = c(AIC(modell_poisson), AIC(modell_nb)),
  dispersion_pearson = c(
    dispersion_pearson(modell_poisson),
    dispersion_pearson(modell_nb)
  ),
  konvergiert = c(
    modell_konvergiert(modell_poisson),
    modell_konvergiert(modell_nb)
  )
) |>
  mutate(
    delta_AIC = AIC - min(AIC, na.rm = TRUE),
    .after = AIC
  )

# Die Pearson-Dispersion wird weiterhin als Diagnose ausgegeben. Für die
# eigentliche Modellwahl ist hier jedoch der AIC maßgeblich, weil beide Modelle
# dieselben 300 Beobachtungen und dieselbe Modellstruktur verwenden.
poisson_ok <- modell_konvergiert(modell_poisson)
nb_ok <- modell_konvergiert(modell_nb)

if (!poisson_ok && !nb_ok) {
  stop("Weder Poisson noch Negativ-Binomial ist stabil konvergiert.")
}

nb_waehlen <-
  nb_ok &&
  (
    !poisson_ok ||
      (
        is.finite(AIC(modell_nb)) &&
          is.finite(AIC(modell_poisson)) &&
          AIC(modell_nb) + aic_schwelle <= AIC(modell_poisson)
      )
  )

if (nb_waehlen) {
  modell_alle <- modell_nb
  modellname_alle <- "Negativ-Binomial"
  modell_reduziert_alle <- glmmTMB(
    formel_ohne_sorte,
    data = endpunkt45,
    family = nbinom2(link = "log")
  )
} else {
  modell_alle <- modell_poisson
  modellname_alle <- "Poisson"
  modell_reduziert_alle <- glmmTMB(
    formel_ohne_sorte,
    data = endpunkt45,
    family = poisson(link = "log")
  )
}

test_sorte_alle <- anova(modell_reduziert_alle, modell_alle)

emm_alle <- emmeans(modell_alle, ~ apfelsorte, type = "response")
paare_alle <- pairs(
  emmeans(modell_alle, ~ apfelsorte),
  adjust = "tukey"
)

write.csv2(
  vergleich_alle,
  file.path(ausgabeordner, "03_Modellvergleich_alle_Reiser.csv"),
  row.names = FALSE
)

write.csv2(
  as.data.frame(emm_alle),
  file.path(
    ausgabeordner,
    "04_Modelladjustierte_Frassstellenzahl_alle_Reiser.csv"
  ),
  row.names = FALSE
)

write.csv2(
  as.data.frame(
    summary(paare_alle, type = "response", infer = c(TRUE, TRUE))
  ),
  file.path(
    ausgabeordner,
    "05_Tukey_Sortenvergleiche_alle_Reiser.csv"
  ),
  row.names = FALSE
)

capture.output(
  {
    cat("FRASSSTELLENZAHL: ALLE 300 REISER\n")
    cat("=================================\n\n")
    cat("Gewählte Modellfamilie:", modellname_alle, "\n\n")
    cat("Vergleich Poisson und Negativ-Binomial:\n")
    print(vergleich_alle)
    cat("\nVollständiges gewähltes Modell:\n")
    print(summary(modell_alle))
    cat("\nGlobaler Likelihood-Ratio-Test des Sorteneffekts:\n")
    print(test_sorte_alle)
    cat("\nModelladjustierte erwartete Fraßstellenzahl:\n")
    print(emm_alle)
    cat("\nTukey-korrigierte Sortenvergleiche:\n")
    print(summary(paare_alle, type = "response"))
  },
  file = file.path(ausgabeordner, "06_Modell_Ausgabe_alle_Reiser.txt")
)


# 7. Teil B: Intensität nur bei angenommenen Reisern ------------------------

analyse_positiv_erfolgreich <- FALSE
fehler_positiv <- NULL

if (
  nrow(positive_reiser) >= 40 &&
    n_distinct(positive_reiser$apfelsorte) == 5 &&
    n_distinct(positive_reiser$flaeche_id) == 3
) {
  ergebnis_positiv <- tryCatch(
    {
      modell_pos_poisson <- glmmTMB(
        formel_voll,
        data = positive_reiser,
        family = truncated_poisson(link = "log")
      )

      modell_pos_nb <- glmmTMB(
        formel_voll,
        data = positive_reiser,
        family = truncated_nbinom2(link = "log")
      )

      vergleich_pos <- data.frame(
        modell = c("Trunkiertes Poisson", "Trunkiertes Negativ-Binomial"),
        AIC = c(AIC(modell_pos_poisson), AIC(modell_pos_nb)),
        dispersion_pearson = c(
          dispersion_pearson(modell_pos_poisson),
          dispersion_pearson(modell_pos_nb)
        ),
        konvergiert = c(
          modell_konvergiert(modell_pos_poisson),
          modell_konvergiert(modell_pos_nb)
        )
      ) |>
        mutate(
          delta_AIC = AIC - min(AIC, na.rm = TRUE),
          .after = AIC
        )

      pos_poisson_ok <- modell_konvergiert(modell_pos_poisson)
      pos_nb_ok <- modell_konvergiert(modell_pos_nb)

      if (!pos_poisson_ok && !pos_nb_ok) {
        stop(
          paste(
            "Weder das trunkierte Poisson- noch das trunkierte",
            "Negativ-Binomial-Modell ist stabil konvergiert."
          )
        )
      }

      pos_nb_waehlen <-
        pos_nb_ok &&
        (
          !pos_poisson_ok ||
            (
              is.finite(AIC(modell_pos_nb)) &&
                is.finite(AIC(modell_pos_poisson)) &&
                AIC(modell_pos_nb) + aic_schwelle <=
                  AIC(modell_pos_poisson)
            )
        )

      if (pos_nb_waehlen) {
        modell_pos <- modell_pos_nb
        modellname_pos <- "Trunkiertes Negativ-Binomial"
        modell_pos_reduziert <- glmmTMB(
          formel_ohne_sorte,
          data = positive_reiser,
          family = truncated_nbinom2(link = "log")
        )
      } else {
        modell_pos <- modell_pos_poisson
        modellname_pos <- "Trunkiertes Poisson"
        modell_pos_reduziert <- glmmTMB(
          formel_ohne_sorte,
          data = positive_reiser,
          family = truncated_poisson(link = "log")
        )
      }

      test_sorte_pos <- anova(modell_pos_reduziert, modell_pos)

      # WICHTIG: Bei einem nullgestutzten Modell liefert die übliche
      # bedingte Antwortskala den Parameter der ungestutzten Ausgangsverteilung.
      # component = "cmean" liefert dagegen den Erwartungswert der tatsächlich
      # beobachtbaren, nullgestutzten Verteilung. Er ist daher immer >= 1.
      emm_pos <- emmeans(
        modell_pos,
        ~ apfelsorte,
        component = "cmean"
      )
      paare_pos <- pairs(emm_pos, adjust = "tukey")

      list(
        vergleich = vergleich_pos,
        modell = modell_pos,
        modellname = modellname_pos,
        test = test_sorte_pos,
        emm = emm_pos,
        paare = paare_pos
      )
    },
    error = function(e) {
      fehler_positiv <<- conditionMessage(e)
      NULL
    }
  )

  if (!is.null(ergebnis_positiv)) {
    analyse_positiv_erfolgreich <- TRUE

    write.csv2(
      ergebnis_positiv$vergleich,
      file.path(
        ausgabeordner,
        "07_Modellvergleich_nur_angenommene_Reiser.csv"
      ),
      row.names = FALSE
    )

    write.csv2(
      as.data.frame(ergebnis_positiv$emm),
      file.path(
        ausgabeordner,
        "08_Modelladjustierte_Frassintensitaet_angenommene_Reiser.csv"
      ),
      row.names = FALSE
    )

    write.csv2(
      as.data.frame(
        summary(
          ergebnis_positiv$paare,
          infer = c(TRUE, TRUE)
        )
      ),
      file.path(
        ausgabeordner,
        "09_Tukey_Sortenvergleiche_angenommene_Reiser.csv"
      ),
      row.names = FALSE
    )

    capture.output(
      {
        cat("FRASSINTENSITAET: NUR ANGENOMMENE REISER\n")
        cat("=========================================\n\n")
        cat("Diese Analyse ist wegen der kleineren Stichprobe explorativ.\n\n")
        cat("Gewählte Modellfamilie:", ergebnis_positiv$modellname, "\n\n")
        cat("Modellvergleich:\n")
        print(ergebnis_positiv$vergleich)
        cat("\nVollständiges gewähltes Modell:\n")
        print(summary(ergebnis_positiv$modell))
        cat("\nGlobaler Likelihood-Ratio-Test des Sorteneffekts:\n")
        print(ergebnis_positiv$test)
        cat(
          paste0(
            "\nModelladjustierte erwartete Fraßstellenzahl innerhalb ",
            "der nullgestutzten Verteilung:\n"
          )
        )
        print(ergebnis_positiv$emm)
        cat("\nTukey-korrigierte Sortenvergleiche:\n")
        print(summary(ergebnis_positiv$paare))
      },
      file = file.path(
        ausgabeordner,
        "10_Modell_Ausgabe_nur_angenommene_Reiser.txt"
      )
    )
  }
}


# 8. Abbildungen ------------------------------------------------------------

plot_alle <- emm_zu_plotdaten(
  emm_alle,
  "Alle Reiser einschließlich Nullwerte"
)

abb_alle <- ggplot(
  plot_alle,
  aes(x = apfelsorte, y = schaetzung, color = apfelsorte)
) +
  geom_errorbar(
    aes(ymin = ci_unten, ymax = ci_oben),
    width = 0.16,
    linewidth = 0.8
  ) +
  geom_point(size = 3) +
  scale_color_manual(
    values = sortenfarben_excel,
    limits = sortenfolge,
    drop = FALSE,
    guide = "none"
  ) +
  labs(
    x = "Apfelsorte",
    y = "Modelladjustierte erwartete Fraßstellenzahl",
    title = "Fraßstellenzahl je Reiser an Tag 45",
    subtitle = paste0(
      "Gewähltes Modell: ",
      modellname_alle,
      "; Fehlerbalken: 95%-Konfidenzintervalle"
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 20, hjust = 1, colour = "black")
  ) +
  theme_schrift_schwarz

ggsave(
  file.path(ausgabeordner, "Abbildung_Frassstellenzahl_alle_Reiser.png"),
  abb_alle,
  width = 19,
  height = 12,
  units = "cm",
  dpi = 300
)

if (analyse_positiv_erfolgreich) {
  plot_pos <- emm_zu_plotdaten(
    ergebnis_positiv$emm,
    "Nur angenommene Reiser"
  )

  if (any(plot_pos$schaetzung < 1 - 1e-8, na.rm = TRUE)) {
    stop(
      paste(
        "Technischer Fehler: Die erwartete Fraßstellenzahl eines",
        "nullgestutzten Modells darf nicht kleiner als 1 sein."
      )
    )
  }

  abb_pos <- ggplot(
    plot_pos,
    aes(x = apfelsorte, y = schaetzung, color = apfelsorte)
  ) +
    geom_errorbar(
      aes(ymin = ci_unten, ymax = ci_oben),
      width = 0.16,
      linewidth = 0.8
    ) +
    geom_point(size = 3) +
    scale_color_manual(
      values = sortenfarben_excel,
      limits = sortenfolge,
      drop = FALSE,
      guide = "none"
    ) +
    labs(
      x = "Apfelsorte",
      y = "Modelladjustierte Fraßstellenzahl bei Annahme",
      title = "Fraßintensität angenommener Reiser an Tag 45",
      subtitle = paste0(
        "Explorative Analyse; gewähltes Modell: ",
        ergebnis_positiv$modellname,
        "; nullgestutzter Erwartungswert mit 95%-Konfidenzintervallen"
      )
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      axis.text.x = element_text(angle = 20, hjust = 1, colour = "black")
    ) +
    theme_schrift_schwarz

  ggsave(
    file.path(
      ausgabeordner,
      "Abbildung_Frassintensitaet_angenommene_Reiser.png"
    ),
    abb_pos,
    width = 19,
    height = 12,
    units = "cm",
    dpi = 300
  )
}


# 9. Verständliche Zusammenfassung -----------------------------------------

p_global_alle <- p_wert_lrt(test_sorte_alle)

zusammenfassung <- c(
  "ERGÄNZUNGSANALYSE: FRAßSTELLENZAHL AN TAG 45",
  "================================================",
  "",
  paste0("Analysierte Reiser insgesamt: ", nrow(endpunkt45)),
  paste0(
    "Reiser ohne Fraßstelle: ",
    sum(endpunkt45$anzahl_frassstellen_kumulativ == 0),
    " (",
    round(
      100 * mean(endpunkt45$anzahl_frassstellen_kumulativ == 0),
      1
    ),
    " %)"
  ),
  paste0("Gewählte Modellfamilie für alle Reiser: ", modellname_alle),
  paste0(
    "AIC-Differenz Poisson minus Negativ-Binomial: ",
    round(AIC(modell_poisson) - AIC(modell_nb), 3)
  ),
  paste(
    "Modellwahl: niedrigster AIC unter den konvergierten Modellen;",
    "das komplexere Negativ-Binomial-Modell muss den AIC um mindestens",
    aic_schwelle,
    "Punkte verbessern."
  ),
  paste0("Globaler p-Wert für Apfelsorte: ", signif(p_global_alle, 4)),
  "",
  "Interpretation von Teil A:",
  paste(
    "Die Analyse aller Reiser verbindet zwei Prozesse:",
    "ob ein Reiser überhaupt angenommen wurde und wie viele Fraßstellen",
    "danach vorhanden waren."
  ),
  "",
  "Interpretation von Teil B:",
  paste(
    "Die Analyse nur angenommener Reiser betrachtet die Fraßintensität",
    "unter bereits angenommenen Reisern. Wegen der kleineren Stichprobe",
    "ist sie ergänzend und vorsichtig zu interpretieren."
  )
)

if (analyse_positiv_erfolgreich) {
  zusammenfassung <- c(
    zusammenfassung,
    paste0(
      "Anzahl angenommener Reiser in Teil B: ",
      nrow(positive_reiser)
    ),
    paste0(
      "Gewählte Modellfamilie in Teil B: ",
      ergebnis_positiv$modellname
    ),
    paste(
      "Die modelladjustierten Werte in Teil B sind Mittelwerte der",
      "nullgestutzten Verteilung (component = 'cmean') und deshalb >= 1."
    ),
    paste0(
      "Globaler p-Wert für Apfelsorte in Teil B: ",
      signif(p_wert_lrt(ergebnis_positiv$test), 4)
    )
  )
} else {
  zusammenfassung <- c(
    zusammenfassung,
    "",
    "Teil B konnte nicht stabil berechnet werden.",
    paste0("Technischer Hinweis: ", fehler_positiv)
  )
}

writeLines(
  zusammenfassung,
  file.path(ausgabeordner, "00_Zusammenfassung_Frassstellenzahl.txt")
)

capture.output(
  sessionInfo(),
  file = file.path(ausgabeordner, "R_SessionInfo_Frassstellenzahl.txt")
)

message("Fraßstellenanalyse abgeschlossen.")
message("Ergebnisse liegen in: ", ausgabeordner)
message("Beginne mit 00_Zusammenfassung_Frassstellenzahl.txt")
