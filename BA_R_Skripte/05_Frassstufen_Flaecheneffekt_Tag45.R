# =============================================================================
# Bachelorarbeit Aaron Sabas
# Sensitivitaetsanalyse: Flaeche fest oder zufaellig
# Zielvariable: geordnete Frassstufe 0 < 1 < 2 < 3 an Tag 45
# Korrigierte Fassung vom 19.09.2026:
# Die von emmeans intern als 1 bis 4 ausgegebenen Kategorien werden fuer die
# Ergebnistabelle wieder eindeutig als Stufe 0 bis Stufe 3 beschriftet.
# Ergaenzung vom 11.10.2026:
# Alle zehn paarweisen Sortenvergleiche fuer Stufe 2/3 statt Stufe 1 unter
# angenommenen Reisern werden bei fester und zufaelliger Flaeche berechnet.
# Die p-Werte der Wald-z-Tests und die 95%-Konfidenzintervalle werden je
# Modell nach Tukey angepasst. Die bestehende Modellspezifikation bleibt erhalten.
# =============================================================================
#
# Hauptanalyse: ordinales gemischtes Modell (cumulative logit mixed model).
# Ergaenzend wird die bereits verwendete explorative Analyse "Stufe 2/3 statt
# Stufe 1 unter angenommenen Reisern" in beiden Flaechenstrukturen verglichen.
#
# START: Skript oeffnen, "Source" anklicken und die R-Masterdatei waehlen.
# =============================================================================


# 1. Pakete -----------------------------------------------------------------

pakete <- c("readxl", "dplyr", "ordinal", "lme4", "emmeans")
fehlende <- pakete[!vapply(pakete, requireNamespace, logical(1), quietly = TRUE)]
if (length(fehlende) > 0) {
  install.packages(fehlende, repos = "https://cloud.r-project.org")
}

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(ordinal)
  library(lme4)
  library(emmeans)
})


# 2. Daten einlesen ----------------------------------------------------------

datei <- file.choose()
ausgabeordner <- file.path(
  dirname(datei),
  "R_Ergebnisse_Vergleich_Flaechenstruktur_Frassstufe"
)
dir.create(ausgabeordner, showWarnings = FALSE, recursive = TRUE)

frass <- read_excel(datei, sheet = "05_Frass_long", col_types = "text")
reiser <- read_excel(datei, sheet = "04_Reiser", col_types = "text")

sortenfolge <- c(
  "Cox Orange", "Kasseler Renette", "Holsteiner Cox",
  "Edelborsdorfer", "Elstar"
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
  select(reiser_id, strauss_id, flaeche_id, apfelsorte, frassstufe_reiser) |>
  left_join(reiser, by = "reiser_id") |>
  mutate(
    frassstufe_ord = ordered(frassstufe_reiser, levels = 0:3),
    durchmesser_01cm = durchmesser_cm_analyse / 0.1,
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
if (any(is.na(endpunkt45$durchmesser_01cm))) {
  stop("Nicht fuer alle Reiser liegt ein Analyse-Durchmesser vor.")
}

write.csv2(
  data.frame(
    kennzahl = c("Reiser", "eindeutige Strauss-IDs",
                 "Strauss-IDs mit genau einer Flaeche"),
    wert = c(nrow(endpunkt45), n_distinct(endpunkt45$strauss_id),
             sum(strauss_zu_flaeche$n_flaechen == 1))
  ),
  file.path(ausgabeordner, "00_Pruefung_IDs_und_Daten.csv"),
  row.names = FALSE
)


# 4. Hilfsfunktionen --------------------------------------------------------

fit_clmm_sicher <- function(formel, daten) {
  warnungen <- character()
  ergebnis <- withCallingHandlers(
    tryCatch(
      ordinal::clmm(
        # Die Zufallsflaechen-Variante besitzt zwei Random-Intercept-Terme.
        # clmm erlaubt adaptive Quadratur (nAGQ > 1) nur bei genau einem
        # Zufallsterm. Deshalb werden beide Vergleichsvarianten einheitlich
        # mit der Laplace-Naeherung nAGQ = 1 geschaetzt.
        formel, data = daten, link = "logit", Hess = TRUE, nAGQ = 1,
        control = ordinal::clmm.control(
          maxIter = 200, gradTol = 1e-5,
          maxLineIter = 200, innerCtrl = "warnOnly"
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

fit_glmer_sicher <- function(formel, daten) {
  warnungen <- character()
  ergebnis <- withCallingHandlers(
    tryCatch(
      glmer(
        formel, data = daten, family = binomial(link = "logit"),
        control = glmerControl(
          optimizer = "bobyqa", optCtrl = list(maxfun = 200000)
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

p_lrt <- function(test) {
  spalte <- grep("Pr\\(", names(test), value = TRUE)
  if (length(spalte) == 0) return(NA_real_)
  as.numeric(test[[spalte[1]]][nrow(test)])
}

korrigiere_stufenlabels <- function(x) {
  x_text <- as.character(x)
  vorhanden <- sort(unique(x_text))

  if (all(vorhanden %in% as.character(1:4))) {
    x_text <- paste("Stufe", as.integer(x_text) - 1L)
  } else if (all(vorhanden %in% as.character(0:3))) {
    x_text <- paste("Stufe", x_text)
  } else if (!all(vorhanden %in% paste("Stufe", 0:3))) {
    stop(
      paste(
        "Unerwartete Kategorien aus emmeans:",
        paste(vorhanden, collapse = ", ")
      )
    )
  }

  factor(x_text, levels = paste("Stufe", 0:3), ordered = TRUE)
}

sd_clmm <- function(modell, gruppe) {
  if (is.null(modell)) return(NA_real_)
  vc <- tryCatch(ordinal::VarCorr(modell), error = function(e) NULL)
  if (is.null(vc) || !gruppe %in% names(vc)) return(NA_real_)
  sqrt(as.numeric(vc[[gruppe]][1, 1]))
}

clmm_diagnostik <- function(fit, struktur) {
  m <- fit$modell
  if (is.null(m)) {
    return(data.frame(
      analyse = "Ordinales Modell 0-3", flaechenstruktur = struktur,
      erfolgreich = FALSE, sd_flaeche = NA_real_, sd_strauss = NA_real_,
      zufallsvarianz_nahe_null = NA,
      warnungen_oder_fehler = paste(c(fit$fehler, fit$warnungen), collapse = " | ")
    ))
  }
  sd_f <- sd_clmm(m, "flaeche_id")
  sd_s <- sd_clmm(m, "strauss_id")
  data.frame(
    analyse = "Ordinales Modell 0-3", flaechenstruktur = struktur,
    erfolgreich = TRUE, sd_flaeche = sd_f, sd_strauss = sd_s,
    zufallsvarianz_nahe_null = any(c(sd_f, sd_s) < 1e-6, na.rm = TRUE),
    warnungen_oder_fehler = if (length(fit$warnungen) == 0) {
      "keine"
    } else {
      paste(fit$warnungen, collapse = " | ")
    }
  )
}


# 5. Ordinale Hauptanalyse --------------------------------------------------

# Da strauss_id bereits flaechenuebergreifend eindeutig ist, ist
# (1 | flaeche_id) + (1 | strauss_id) hier die explizite Schreibweise der
# verschachtelten Struktur. Es werden keine Straeusse zusammengewuerfelt.
formeln_ordinal <- list(
  Fest = list(
    voll = frassstufe_ord ~
      apfelsorte + flaeche_id + durchmesser_01cm + (1 | strauss_id),
    reduziert = frassstufe_ord ~
      flaeche_id + durchmesser_01cm + (1 | strauss_id)
  ),
  Zufaellig_verschachtelt = list(
    voll = frassstufe_ord ~
      apfelsorte + durchmesser_01cm +
      (1 | flaeche_id) + (1 | strauss_id),
    reduziert = frassstufe_ord ~
      durchmesser_01cm + (1 | flaeche_id) + (1 | strauss_id)
  )
)

hauptaussagen <- list()
diagnostik <- list()
tukey_tabellen <- list()
stufenwahrscheinlichkeiten <- list()
modelle_ordinal <- list()

for (struktur in names(formeln_ordinal)) {
  fit_voll <- fit_clmm_sicher(formeln_ordinal[[struktur]]$voll, endpunkt45)
  fit_red <- fit_clmm_sicher(formeln_ordinal[[struktur]]$reduziert, endpunkt45)
  diagnostik[[length(diagnostik) + 1]] <- clmm_diagnostik(fit_voll, struktur)
  modelle_ordinal[[struktur]] <- list(voll = fit_voll$modell,
                                      reduziert = fit_red$modell)

  if (is.null(fit_voll$modell) || is.null(fit_red$modell)) {
    hauptaussagen[[length(hauptaussagen) + 1]] <- data.frame(
      analyse = "Ordinales Modell 0-3", flaechenstruktur = struktur,
      n_reiser = nrow(endpunkt45), AIC = NA_real_,
      globaler_p_wert_apfelsorte = NA_real_
    )
    next
  }

  test_sorte <- anova(fit_red$modell, fit_voll$modell)
  hauptaussagen[[length(hauptaussagen) + 1]] <- data.frame(
    analyse = "Ordinales Modell 0-3", flaechenstruktur = struktur,
    n_reiser = nrow(endpunkt45), AIC = AIC(fit_voll$modell),
    globaler_p_wert_apfelsorte = p_lrt(test_sorte)
  )

  emm_latent <- emmeans(fit_voll$modell, ~ apfelsorte, mode = "latent")
  paar_df <- as.data.frame(summary(
    pairs(emm_latent, adjust = "tukey"), infer = c(TRUE, TRUE)
  ))
  paar_df$flaechenstruktur <- struktur
  tukey_tabellen[[length(tukey_tabellen) + 1]] <- paar_df

  prob_df <- as.data.frame(emmeans(
    fit_voll$modell,
    ~ frassstufe_ord | apfelsorte,
    mode = "prob"
  )) |>
    mutate(
      frassstufe_ord = korrigiere_stufenlabels(frassstufe_ord)
    )
  prob_df$flaechenstruktur <- struktur
  stufenwahrscheinlichkeiten[[length(stufenwahrscheinlichkeiten) + 1]] <- prob_df
}


# 6. Ergaenzend: Stufe 2/3 statt 1 unter angenommenen Reisern --------------

angenommene <- endpunkt45 |>
  filter(frassstufe_reiser > 0) |>
  mutate(starke_stufe = as.integer(frassstufe_reiser >= 2)) |>
  droplevels()

formeln_stark <- list(
  Fest = list(
    voll = starke_stufe ~
      apfelsorte + flaeche_id + durchmesser_01cm + (1 | strauss_id),
    reduziert = starke_stufe ~
      flaeche_id + durchmesser_01cm + (1 | strauss_id)
  ),
  Zufaellig_verschachtelt = list(
    voll = starke_stufe ~
      apfelsorte + durchmesser_01cm + (1 | flaeche_id / strauss_id),
    reduziert = starke_stufe ~
      durchmesser_01cm + (1 | flaeche_id / strauss_id)
  )
)

modelle_stark <- list()
tukey_stark_tabellen <- list()
if (nrow(angenommene) >= 40 && sum(angenommene$starke_stufe) >= 10 &&
    sum(angenommene$starke_stufe == 0) >= 10) {
  for (struktur in names(formeln_stark)) {
    fit_voll <- fit_glmer_sicher(formeln_stark[[struktur]]$voll, angenommene)
    fit_red <- fit_glmer_sicher(formeln_stark[[struktur]]$reduziert, angenommene)
    modelle_stark[[struktur]] <- list(voll = fit_voll$modell,
                                      reduziert = fit_red$modell)
    if (!is.null(fit_voll$modell) && !is.null(fit_red$modell)) {
      test_sorte <- anova(fit_red$modell, fit_voll$modell, test = "Chisq")
      hauptaussagen[[length(hauptaussagen) + 1]] <- data.frame(
        analyse = "Explorativ: Stufe 2/3 statt 1 unter angenommenen",
        flaechenstruktur = struktur, n_reiser = nrow(angenommene),
        AIC = AIC(fit_voll$modell),
        globaler_p_wert_apfelsorte = p_lrt(test_sorte)
      )

      # Alle Sortenpaare werden unabhaengig vom globalen p-Wert geprueft.
      # Die Tests erfolgen auf der Logit-Skala. type = "response" gibt
      # Odds Ratios und ihre Tukey-angepassten 95%-Konfidenzintervalle aus.
      # Odds Ratio > 1 bedeutet fuer die zuerst genannte Sorte hoehere
      # Chancen auf Stufe 2/3 statt Stufe 1 unter angenommenen Reisern.
      emm_stark <- emmeans(fit_voll$modell, ~ apfelsorte, type = "response")
      paar_stark <- pairs(emm_stark, adjust = "tukey")
      paar_stark_ausgabe <- summary(
        paar_stark, type = "response", infer = c(TRUE, TRUE),
        level = 0.95, adjust = "tukey"
      )
      paar_stark_df <- as.data.frame(paar_stark_ausgabe)
      paar_stark_df$flaechenstruktur <- struktur
      tukey_stark_tabellen[[length(tukey_stark_tabellen) + 1]] <- paar_stark_df
      modelle_stark[[struktur]]$paarweise <- paar_stark_ausgabe

      diagnostik[[length(diagnostik) + 1]] <- data.frame(
        analyse = "Explorativ: Stufe 2/3 statt 1 unter angenommenen",
        flaechenstruktur = struktur, erfolgreich = TRUE,
        sd_flaeche = if (struktur == "Fest") NA_real_ else {
          as.data.frame(VarCorr(fit_voll$modell)) |>
            filter(grp == "flaeche_id") |>
            pull(sdcor) |>
            dplyr::first(default = NA_real_)
        },
        sd_strauss = as.data.frame(VarCorr(fit_voll$modell)) |>
          filter(grepl("strauss_id", grp)) |>
          pull(sdcor) |>
          dplyr::first(default = NA_real_),
        zufallsvarianz_nahe_null = isSingular(fit_voll$modell, tol = 1e-4),
        warnungen_oder_fehler = if (length(fit_voll$warnungen) == 0) {
          "keine"
        } else {
          paste(fit_voll$warnungen, collapse = " | ")
        }
      )
    } else {
      diagnostik[[length(diagnostik) + 1]] <- data.frame(
        analyse = "Explorativ: Stufe 2/3 statt 1 unter angenommenen",
        flaechenstruktur = struktur, erfolgreich = FALSE,
        sd_flaeche = NA_real_, sd_strauss = NA_real_,
        zufallsvarianz_nahe_null = NA,
        warnungen_oder_fehler = paste(
          c(fit_voll$fehler, fit_red$fehler,
            fit_voll$warnungen, fit_red$warnungen),
          collapse = " | "
        )
      )
    }
  }
}

hauptaussagen <- bind_rows(hauptaussagen)
diagnostik <- bind_rows(diagnostik)
tukey_tabellen <- bind_rows(tukey_tabellen)
tukey_stark_tabellen <- bind_rows(tukey_stark_tabellen)
stufenwahrscheinlichkeiten <- bind_rows(stufenwahrscheinlichkeiten)


# 7. Ergebnisse speichern ---------------------------------------------------

write.csv2(hauptaussagen,
           file.path(ausgabeordner, "01_Vergleich_Hauptaussagen.csv"),
           row.names = FALSE)
write.csv2(diagnostik,
           file.path(ausgabeordner, "02_Modell_Diagnostik.csv"),
           row.names = FALSE)
write.csv2(tukey_tabellen,
           file.path(ausgabeordner, "03_Tukey_Ordinales_Modell.csv"),
           row.names = FALSE)
write.csv2(stufenwahrscheinlichkeiten,
           file.path(ausgabeordner, "04_Adjustierte_Stufenwahrscheinlichkeiten.csv"),
           row.names = FALSE)

datei_tukey_stark <- file.path(
  ausgabeordner, "06_Tukey_Stufe2oder3_unter_angenommenen_Reisern.csv"
)
if (nrow(tukey_stark_tabellen) > 0) {
  write.csv2(tukey_stark_tabellen, datei_tukey_stark, row.names = FALSE)
} else {
  # Bei uebersprungener oder fehlgeschlagener Teilanalyse keine veraltete
  # Ergebnistabelle aus einem vorherigen Durchlauf stehen lassen.
  if (file.exists(datei_tukey_stark)) unlink(datei_tukey_stark)
  message("Keine paarweisen Ergebnisse fuer Stufe 2/3 statt Stufe 1 vorhanden.")
}

capture.output(
  {
    cat("VERGLEICH DER FLAECHENSTRUKTUR: FRASSSTUFE\n")
    cat("=========================================\n\n")
    print(hauptaussagen)
    cat("\nMODELLDIAGNOSTIK\n")
    print(diagnostik)
    for (struktur in names(modelle_ordinal)) {
      cat("\n\nORDINALES MODELL - ", struktur, "\n", sep = "")
      if (!is.null(modelle_ordinal[[struktur]]$voll)) {
        print(summary(modelle_ordinal[[struktur]]$voll))
        cat("\nGlobaler Sortentest:\n")
        print(anova(modelle_ordinal[[struktur]]$reduziert,
                    modelle_ordinal[[struktur]]$voll))
      }
    }
    for (struktur in names(modelle_stark)) {
      cat("\n\nEXPLORATIVES BINOMIALES MODELL - ", struktur, "\n", sep = "")
      if (!is.null(modelle_stark[[struktur]]$voll)) {
        print(summary(modelle_stark[[struktur]]$voll))
        if (!is.null(modelle_stark[[struktur]]$reduziert)) {
          cat("\nGlobaler Sortentest:\n")
          print(anova(modelle_stark[[struktur]]$reduziert,
                      modelle_stark[[struktur]]$voll, test = "Chisq"))
        }
        if (!is.null(modelle_stark[[struktur]]$paarweise)) {
          cat("\nAlle paarweisen Sortenvergleiche: Stufe 2/3 statt Stufe 1\n")
          cat("Wald-z-Tests mit Tukey-Anpassung der p-Werte und 95%-Konfidenzintervalle.\n")
          print(modelle_stark[[struktur]]$paarweise)
        }
      }
    }
  },
  file = file.path(ausgabeordner, "05_Vollstaendige_Modellausgaben.txt")
)

writeLines(
  c(
    "VERGLEICH FESTE GEGEN ZUFAELLIGE FLAECHE: FRASSSTUFE",
    "=====================================================",
    "",
    "Die ordinale Hauptanalyse beruecksichtigt die Ordnung 0 < 1 < 2 < 3.",
    "Die zweite Analyse (Stufe 2/3 statt 1) ist nur ergaenzend und explorativ.",
    "Verglichen wird jeweils die Behandlung der Flaeche.",
    "",
    "Bei beiden Analysen werden alle Sortenpaare je Flaechenstruktur verglichen.",
    "Die Tukey-Anpassung erfolgt getrennt fuer jedes Modell.",
    "03_Tukey_Ordinales_Modell.csv enthaelt die Vergleiche fuer Stufe 0 bis 3.",
    "06_Tukey_Stufe2oder3_unter_angenommenen_Reisern.csv enthaelt die",
    "Vergleiche fuer Stufe 2/3 statt Stufe 1 unter angenommenen Reisern.",
    "Bei fuenf vorhandenen Sorten sind dies zehn Vergleiche je Modell,",
    "also 20 Zeilen in der jeweiligen Tabelle bei zwei Flaechenstrukturen.",
    "Odds Ratios in der Teilanalyse beziehen sich auf die zuerst genannte",
    "Sorte im Verhaeltnis zur zweiten Sorte. Werte ueber 1 bedeuten hoehere",
    "Chancen auf Stufe 2/3 statt Stufe 1 unter angenommenen Reisern.",
    "Die Tests werden unabhaengig von der Signifikanz des globalen Tests berechnet.",
    "Die neue Tabelle wird bei jedem erfolgreichen Durchlauf ueberschrieben.",
    "",
    "Bei nur drei Flaechen kann die Flaechenvarianz instabil oder nahe null sein.",
    "Die Strauss-IDs wurden als flaechenuebergreifend eindeutig geprueft."
  ),
  file.path(ausgabeordner, "00_Lesehinweis.txt")
)

capture.output(sessionInfo(), file = file.path(ausgabeordner, "R_SessionInfo.txt"))
message("Analyse abgeschlossen.")
message("Ergebnisse liegen in: ", ausgabeordner)
