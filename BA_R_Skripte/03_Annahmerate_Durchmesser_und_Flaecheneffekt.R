# =============================================================================
# Bachelorarbeit Aaron Sabas
# Sensitivitaetsanalyse: Flaeche als fester oder zufaelliger Effekt
# Zielvariable: Annahme eines Steckreisers bis Tag 45 (ja/nein)
# =============================================================================
#
# Dieses Skript vergleicht fuer dieselben Daten zwei Modellstrukturen:
#
# A) Bisheriges Modell:
#    angenommen ~ Apfelsorte + Flaeche + Durchmesser + (1 | Strauss)
#
# B) Von Holger Sennhenn-Reulen vorgeschlagene Vergleichsvariante:
#    angenommen ~ Apfelsorte + Durchmesser + (1 | Flaeche / Strauss)
#
# Die Flaeche ist in B ein zufaelliger Effekt. Weil es nur drei Flaechen gibt,
# kann ihre Varianz instabil geschaetzt oder mit null angegeben werden. Das ist
# kein Grund, das Ergebnis zu verbergen, sondern ein Teil der Sensitivitaets-
# analyse. Entscheidend ist, ob sich Sorteneffekt, Elstar-Kasseler-Vergleich,
# Richtung und Unsicherheit wesentlich aendern.
#
# Zusaetzlich werden die drei bereits verwendeten Durchmesservarianten geprueft:
# 1. alle 300 Reiser mit Analyse-Durchmesser einschliesslich 11 Mittelwerten,
# 2. alle 300 Reiser ohne Durchmesserterm,
# 3. nur 289 Reiser mit direkt gemessenem Durchmesser.
#
# START:
# 1. Skript in RStudio oeffnen.
# 2. Auf "Source" klicken.
# 3. BA_Datensatz_R_Master_aktualisiert.xlsx auswaehlen.
# 4. Ergebnisse stehen im Ordner
#    R_Ergebnisse_Vergleich_Flaechenstruktur_Annahme.
# =============================================================================


# 1. Pakete -----------------------------------------------------------------

pakete <- c("readxl", "dplyr", "lme4", "emmeans")

fehlende_pakete <- pakete[
  !vapply(pakete, requireNamespace, logical(1), quietly = TRUE)
]

if (length(fehlende_pakete) > 0) {
  install.packages(fehlende_pakete, repos = "https://cloud.r-project.org")
}

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(lme4)
  library(emmeans)
})


# 2. Datei auswaehlen und Daten vorbereiten ---------------------------------

datei <- file.choose()

ausgabeordner <- file.path(
  dirname(datei),
  "R_Ergebnisse_Vergleich_Flaechenstruktur_Annahme"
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
    durchmesser_cm_analyse = as.numeric(durchmesser_cm_analyse),
    durchmesser_cm_gemessen = as.numeric(durchmesser_cm_gemessen),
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
    durchmesser_gemessen_01cm = durchmesser_cm_gemessen / 0.1,
    strauss_id = factor(strauss_id)
  )


# 3. Daten- und ID-Pruefung -------------------------------------------------

if (nrow(endpunkt45) != 300 || n_distinct(endpunkt45$reiser_id) != 300) {
  stop("Tag 45 enthaelt nicht genau 300 eindeutige Reiser.")
}

if (n_distinct(endpunkt45$strauss_id) != 60) {
  stop("Es wurden nicht genau 60 eindeutige Strauss-IDs gefunden.")
}

strauss_zu_flaeche <- endpunkt45 |>
  distinct(strauss_id, flaeche_id) |>
  count(strauss_id, name = "n_flaechen")

if (any(strauss_zu_flaeche$n_flaechen != 1)) {
  stop("Mindestens eine Strauss-ID kommt in mehreren Flaechen vor.")
}

if (any(is.na(endpunkt45$durchmesser_analyse_01cm))) {
  stop("Nicht fuer alle 300 Reiser liegt ein Analyse-Durchmesser vor.")
}

if (sum(!is.na(endpunkt45$durchmesser_gemessen_01cm)) != 289) {
  warning(
    "Es wurden nicht genau 289 direkt gemessene Durchmesser gefunden. ",
    "Die tatsaechlich vorhandene Anzahl wird verwendet."
  )
}

id_pruefung <- data.frame(
  kennzahl = c(
    "Reiser an Tag 45",
    "Eindeutige Strauss-IDs",
    "Strauss-IDs mit genau einer Flaeche",
    "Analyse-Durchmesser vorhanden",
    "Direkt gemessene Durchmesser vorhanden"
  ),
  wert = c(
    nrow(endpunkt45),
    n_distinct(endpunkt45$strauss_id),
    sum(strauss_zu_flaeche$n_flaechen == 1),
    sum(!is.na(endpunkt45$durchmesser_analyse_01cm)),
    sum(!is.na(endpunkt45$durchmesser_gemessen_01cm))
  )
)

write.csv2(
  id_pruefung,
  file.path(ausgabeordner, "00_Pruefung_IDs_und_Daten.csv"),
  row.names = FALSE
)


# 4. Hilfsfunktionen --------------------------------------------------------

fit_glmer_sicher <- function(formel, daten) {
  warnungen <- character()

  ergebnis <- withCallingHandlers(
    tryCatch(
      glmer(
        formel,
        data = daten,
        family = binomial(link = "logit"),
        control = glmerControl(
          optimizer = "bobyqa",
          optCtrl = list(maxfun = 200000)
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
    modell = if (inherits(ergebnis, "error")) NULL else ergebnis,
    fehler = if (inherits(ergebnis, "error")) conditionMessage(ergebnis) else "",
    warnungen = unique(warnungen)
  )
}

p_wert_lrt <- function(test) {
  spalte <- grep("Pr\\(", names(test), value = TRUE)
  if (length(spalte) == 0) return(NA_real_)
  as.numeric(test[[spalte[1]]][nrow(test)])
}

p_wert_term <- function(modell, term) {
  if (is.null(modell)) return(NA_real_)
  koef <- coef(summary(modell))
  if (!term %in% rownames(koef)) return(NA_real_)
  as.numeric(koef[term, "Pr(>|z|)"])
}

zufalls_sd <- function(modell, gruppe) {
  if (is.null(modell)) return(NA_real_)
  vc <- as.data.frame(VarCorr(modell))
  treffer <- which(vc$grp == gruppe & is.na(vc$var2))
  if (length(treffer) == 0) return(NA_real_)
  as.numeric(vc$sdcor[treffer[1]])
}

diagnostik_modell <- function(fit, modellvariante, flaechenstruktur) {
  modell <- fit$modell

  if (is.null(modell)) {
    return(data.frame(
      modellvariante,
      flaechenstruktur,
      erfolgreich = FALSE,
      singulaer = NA,
      sd_flaeche = NA_real_,
      sd_strauss = NA_real_,
      konvergenzmeldung = fit$fehler,
      warnungen = paste(fit$warnungen, collapse = " | ")
    ))
  }

  vc <- as.data.frame(VarCorr(modell))
  strauss_gruppe <- setdiff(unique(vc$grp), "flaeche_id")[1]
  meldung <- modell@optinfo$conv$lme4$messages

  data.frame(
    modellvariante,
    flaechenstruktur,
    erfolgreich = TRUE,
    singulaer = isSingular(modell, tol = 1e-4),
    sd_flaeche = zufalls_sd(modell, "flaeche_id"),
    sd_strauss = zufalls_sd(modell, strauss_gruppe),
    konvergenzmeldung = if (is.null(meldung)) {
      "keine"
    } else {
      paste(meldung, collapse = " | ")
    },
    warnungen = if (length(fit$warnungen) == 0) {
      "keine"
    } else {
      paste(fit$warnungen, collapse = " | ")
    }
  )
}

extrahiere_elstar_kasseler <- function(paare) {
  x <- as.data.frame(
    summary(paare, type = "response", infer = c(TRUE, TRUE))
  )

  idx <- grep(
    "Kasseler Renette.*Elstar|Elstar.*Kasseler Renette",
    x$contrast
  )[1]

  if (is.na(idx)) {
    return(data.frame(
      odds_ratio_elstar_zu_kasseler = NA_real_,
      ci_unten = NA_real_,
      ci_oben = NA_real_,
      p_tukey = NA_real_
    ))
  }

  or_spalte <- intersect(c("odds.ratio", "ratio"), names(x))[1]
  unten <- intersect(c("asymp.LCL", "lower.CL"), names(x))[1]
  oben <- intersect(c("asymp.UCL", "upper.CL"), names(x))[1]

  or_wert <- x[[or_spalte]][idx]
  ci_u <- x[[unten]][idx]
  ci_o <- x[[oben]][idx]

  if (grepl("^Kasseler Renette", x$contrast[idx])) {
    or_wert <- 1 / or_wert
    neue_untergrenze <- 1 / ci_o
    neue_obergrenze <- 1 / ci_u
    ci_u <- neue_untergrenze
    ci_o <- neue_obergrenze
  }

  data.frame(
    odds_ratio_elstar_zu_kasseler = or_wert,
    ci_unten = ci_u,
    ci_oben = ci_o,
    p_tukey = x$p.value[idx]
  )
}


# 5. Modelle schaetzen ------------------------------------------------------

varianten <- list(
  list(
    name = "Alle 300 mit Analyse-Durchmesser",
    daten = endpunkt45,
    durchmesserterm = "durchmesser_analyse_01cm"
  ),
  list(
    name = "Alle 300 ohne Durchmesserterm",
    daten = endpunkt45,
    durchmesserterm = NULL
  ),
  list(
    name = "Nur direkt gemessene Durchmesser",
    daten = endpunkt45 |>
      filter(!is.na(durchmesser_gemessen_01cm)) |>
      droplevels(),
    durchmesserterm = "durchmesser_gemessen_01cm"
  )
)

hauptaussagen <- list()
diagnostik <- list()
tukey_tabellen <- list()
wahrscheinlichkeiten <- list()
modell_speicher <- list()

for (variante in varianten) {
  zusatz <- if (is.null(variante$durchmesserterm)) {
    ""
  } else {
    paste0(" + ", variante$durchmesserterm)
  }

  formeln <- list(
    Fest = list(
      voll = as.formula(paste0(
        "angenommen ~ apfelsorte + flaeche_id",
        zusatz,
        " + (1 | strauss_id)"
      )),
      reduziert = as.formula(paste0(
        "angenommen ~ flaeche_id",
        zusatz,
        " + (1 | strauss_id)"
      ))
    ),
    Zufaellig_verschachtelt = list(
      voll = as.formula(paste0(
        "angenommen ~ apfelsorte",
        zusatz,
        " + (1 | flaeche_id / strauss_id)"
      )),
      reduziert = as.formula(paste0(
        "angenommen ~ 1",
        zusatz,
        " + (1 | flaeche_id / strauss_id)"
      ))
    )
  )

  for (struktur in names(formeln)) {
    fit_voll <- fit_glmer_sicher(
      formeln[[struktur]]$voll,
      variante$daten
    )
    fit_reduziert <- fit_glmer_sicher(
      formeln[[struktur]]$reduziert,
      variante$daten
    )

    diagnostik[[length(diagnostik) + 1]] <- diagnostik_modell(
      fit_voll,
      variante$name,
      struktur
    )

    schluessel <- paste(variante$name, struktur, sep = "__")
    modell_speicher[[schluessel]] <- list(
      voll = fit_voll$modell,
      reduziert = fit_reduziert$modell
    )

    if (is.null(fit_voll$modell) || is.null(fit_reduziert$modell)) {
      hauptaussagen[[length(hauptaussagen) + 1]] <- data.frame(
        modellvariante = variante$name,
        flaechenstruktur = struktur,
        n_reiser = nrow(variante$daten),
        AIC = NA_real_,
        globaler_p_wert_apfelsorte = NA_real_,
        p_wert_durchmesser = NA_real_,
        odds_ratio_elstar_zu_kasseler = NA_real_,
        ci_unten = NA_real_,
        ci_oben = NA_real_,
        p_tukey_elstar_kasseler = NA_real_
      )
      next
    }

    test_sorte <- anova(
      fit_reduziert$modell,
      fit_voll$modell,
      test = "Chisq"
    )

    emm <- emmeans(fit_voll$modell, ~ apfelsorte, type = "response")
    paare <- pairs(
      emmeans(fit_voll$modell, ~ apfelsorte),
      adjust = "tukey"
    )

    elstar_kasseler <- extrahiere_elstar_kasseler(paare)

    hauptaussagen[[length(hauptaussagen) + 1]] <- data.frame(
      modellvariante = variante$name,
      flaechenstruktur = struktur,
      n_reiser = nrow(variante$daten),
      AIC = AIC(fit_voll$modell),
      globaler_p_wert_apfelsorte = p_wert_lrt(test_sorte),
      p_wert_durchmesser = if (is.null(variante$durchmesserterm)) {
        NA_real_
      } else {
        p_wert_term(fit_voll$modell, variante$durchmesserterm)
      },
      odds_ratio_elstar_zu_kasseler =
        elstar_kasseler$odds_ratio_elstar_zu_kasseler,
      ci_unten = elstar_kasseler$ci_unten,
      ci_oben = elstar_kasseler$ci_oben,
      p_tukey_elstar_kasseler = elstar_kasseler$p_tukey
    )

    tukey_df <- as.data.frame(
      summary(paare, type = "response", infer = c(TRUE, TRUE))
    )
    tukey_df$modellvariante <- variante$name
    tukey_df$flaechenstruktur <- struktur
    tukey_tabellen[[length(tukey_tabellen) + 1]] <- tukey_df

    emm_df <- as.data.frame(emm)
    emm_df$modellvariante <- variante$name
    emm_df$flaechenstruktur <- struktur
    wahrscheinlichkeiten[[length(wahrscheinlichkeiten) + 1]] <- emm_df
  }
}

hauptaussagen <- bind_rows(hauptaussagen)
diagnostik <- bind_rows(diagnostik)
tukey_tabellen <- bind_rows(tukey_tabellen)
wahrscheinlichkeiten <- bind_rows(wahrscheinlichkeiten)


# 6. Ergebnisse speichern ---------------------------------------------------

write.csv2(
  hauptaussagen,
  file.path(ausgabeordner, "01_Vergleich_Hauptaussagen.csv"),
  row.names = FALSE
)

write.csv2(
  diagnostik,
  file.path(ausgabeordner, "02_Modell_Diagnostik.csv"),
  row.names = FALSE
)

write.csv2(
  tukey_tabellen,
  file.path(ausgabeordner, "03_Tukey_alle_Varianten.csv"),
  row.names = FALSE
)

write.csv2(
  wahrscheinlichkeiten,
  file.path(ausgabeordner, "04_Adjustierte_Annahmewahrscheinlichkeiten.csv"),
  row.names = FALSE
)

capture.output(
  {
    cat("VERGLEICH DER FLAECHENSTRUKTUR: ANNAHME BIS TAG 45\n")
    cat("======================================================\n\n")
    print(hauptaussagen)
    cat("\nMODELLDIAGNOSTIK\n")
    print(diagnostik)

    for (name in names(modell_speicher)) {
      cat("\n\n", paste(rep("-", 78), collapse = ""), "\n", sep = "")
      cat(name, "\n")
      cat(paste(rep("-", 78), collapse = ""), "\n")

      if (is.null(modell_speicher[[name]]$voll)) {
        cat("Das vollstaendige Modell konnte nicht geschaetzt werden.\n")
      } else {
        print(summary(modell_speicher[[name]]$voll))
        cat("\nGlobaler Sortentest:\n")
        print(anova(
          modell_speicher[[name]]$reduziert,
          modell_speicher[[name]]$voll,
          test = "Chisq"
        ))
      }
    }
  },
  file = file.path(ausgabeordner, "05_Vollstaendige_Modellausgaben.txt")
)

writeLines(
  c(
    "VERGLEICH FESTE GEGEN ZUFAELLIGE FLAECHE",
    "========================================",
    "",
    "Die bisherigen Modelle mit fester Flaeche wurden nicht ersetzt.",
    "Dieses Skript ist eine Sensitivitaetsanalyse entsprechend Holgers Hinweis.",
    "",
    "Primaer zu vergleichen sind:",
    "- globaler p-Wert der Apfelsorte,",
    "- Odds Ratio und Tukey-p-Wert Elstar gegen Kasseler Renette,",
    "- Richtung und Groesse der adjustierten Wahrscheinlichkeiten,",
    "- Konvergenzwarnungen und Singularitaet,",
    "- geschaetzte Standardabweichung des Flaecheneffekts.",
    "",
    "Bei nur drei Flaechen kann das Zufallsmodell singulaer oder instabil sein.",
    "Ein kleinerer AIC allein entscheidet nicht, welche Struktur fachlich richtig ist.",
    "Die Strauss-IDs wurden geprueft und sind flaechenuebergreifend eindeutig."
  ),
  file.path(ausgabeordner, "00_Lesehinweis.txt")
)

capture.output(
  sessionInfo(),
  file = file.path(ausgabeordner, "R_SessionInfo.txt")
)

message("Analyse abgeschlossen.")
message("Ergebnisse liegen in: ", ausgabeordner)

