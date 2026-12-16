# =============================================================================
# Bachelorarbeit Aaron Sabas
# Sensitivitaetsanalyse: Flaeche fest oder zufaellig
# Zielvariable: kumulative Frassstellenzahl je Reiser an Tag 45
# Korrigierte Fassung vom 19.09.2026:
# Paarvergleiche werden je nach emmeans-Ausgabe als Verhaeltnis oder Differenz
# erkannt. Die Modellformeln wurden gegenueber der ersten Fassung nicht geaendert.
# =============================================================================
#
# Verglichen werden fuer exakt dieselben Daten:
#
# A) bisherige Struktur:
#    ... ~ Apfelsorte + Flaeche + Durchmesser + (1 | Strauss)
#
# B) Vergleichsstruktur nach Holgers Hinweis:
#    ... ~ Apfelsorte + Durchmesser + (1 | Flaeche / Strauss)
#
# Zwei bereits begruendete Zielbereiche werden getrennt ausgewertet:
# 1. alle 300 Reiser einschliesslich Nullen: Negativ-Binomial-Modell,
# 2. nur angenommene Reiser: nullgestutztes (trunkiertes) Poisson-Modell.
#
# START: Skript oeffnen, "Source" anklicken und die R-Masterdatei waehlen.
# =============================================================================


# 1. Pakete -----------------------------------------------------------------

pakete <- c("readxl", "dplyr", "glmmTMB", "emmeans")
fehlende <- pakete[!vapply(pakete, requireNamespace, logical(1), quietly = TRUE)]
if (length(fehlende) > 0) {
  install.packages(fehlende, repos = "https://cloud.r-project.org")
}

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(glmmTMB)
  library(emmeans)
})


# 2. Daten einlesen ----------------------------------------------------------

datei <- file.choose()
ausgabeordner <- file.path(
  dirname(datei),
  "R_Ergebnisse_Vergleich_Flaechenstruktur_Frassstellenzahl"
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
    anzahl_frassstellen_kumulativ = as.integer(anzahl_frassstellen_kumulativ),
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
    reiser_id, strauss_id, flaeche_id, apfelsorte,
    frassstufe_reiser, anzahl_frassstellen_kumulativ
  ) |>
  left_join(reiser, by = "reiser_id") |>
  mutate(
    angenommen = as.integer(frassstufe_reiser > 0),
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
if (any(is.na(endpunkt45$anzahl_frassstellen_kumulativ))) {
  stop("An Tag 45 fehlen Werte der Frassstellenzahl.")
}
if (any(endpunkt45$angenommen == 0 &
        endpunkt45$anzahl_frassstellen_kumulativ > 0)) {
  stop("Widerspruch: nicht angenommener Reiser mit positiver Frassstellenzahl.")
}

positive_reiser <- endpunkt45 |>
  filter(angenommen == 1, anzahl_frassstellen_kumulativ > 0) |>
  droplevels()

id_pruefung <- data.frame(
  kennzahl = c(
    "Reiser gesamt", "angenommene Reiser", "eindeutige Strauss-IDs",
    "Strauss-IDs mit genau einer Flaeche"
  ),
  wert = c(
    nrow(endpunkt45), nrow(positive_reiser),
    n_distinct(endpunkt45$strauss_id),
    sum(strauss_zu_flaeche$n_flaechen == 1)
  )
)
write.csv2(
  id_pruefung,
  file.path(ausgabeordner, "00_Pruefung_IDs_und_Daten.csv"),
  row.names = FALSE
)


# 4. Hilfsfunktionen --------------------------------------------------------

fit_tmb_sicher <- function(formel, daten, familie) {
  warnungen <- character()
  ergebnis <- withCallingHandlers(
    tryCatch(
      glmmTMB(
        formel,
        data = daten,
        family = familie,
        control = glmmTMBControl(
          optCtrl = list(iter.max = 20000, eval.max = 20000)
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

zufalls_sd_tmb <- function(modell, muster) {
  if (is.null(modell)) return(NA_real_)
  vc <- tryCatch(as.data.frame(VarCorr(modell)), error = function(e) NULL)
  if (is.null(vc) || !"grp" %in% names(vc)) return(NA_real_)
  idx <- grep(muster, vc$grp)[1]
  if (is.na(idx)) return(NA_real_)
  as.numeric(vc$sdcor[idx])
}

diagnostik_tmb <- function(fit, analyse, struktur) {
  m <- fit$modell
  if (is.null(m)) {
    return(data.frame(
      analyse, flaechenstruktur = struktur, erfolgreich = FALSE,
      konvergenzcode = NA_integer_, hesse_matrix_positiv = NA,
      sd_flaeche = NA_real_, sd_strauss = NA_real_,
      zufallsvarianz_nahe_null = NA,
      warnungen_oder_fehler = paste(c(fit$fehler, fit$warnungen), collapse = " | ")
    ))
  }
  sd_f <- zufalls_sd_tmb(m, "^flaeche_id$")
  sd_s <- zufalls_sd_tmb(m, "strauss_id")
  data.frame(
    analyse,
    flaechenstruktur = struktur,
    erfolgreich = TRUE,
    konvergenzcode = m$fit$convergence,
    hesse_matrix_positiv = isTRUE(m$sdr$pdHess),
    sd_flaeche = sd_f,
    sd_strauss = sd_s,
    zufallsvarianz_nahe_null = any(c(sd_f, sd_s) < 1e-6, na.rm = TRUE),
    warnungen_oder_fehler = if (length(fit$warnungen) == 0) {
      "keine"
    } else {
      paste(fit$warnungen, collapse = " | ")
    }
  )
}

extrahiere_elstar_kasseler <- function(paare) {
  x <- as.data.frame(summary(paare, type = "response", infer = c(TRUE, TRUE)))
  idx <- grep("Kasseler Renette.*Elstar|Elstar.*Kasseler Renette", x$contrast)[1]
  if (is.na(idx)) {
    return(data.frame(
      effektmass = "nicht gefunden",
      schaetzwert_elstar_vs_kasseler = NA_real_,
      ci_unten = NA_real_, ci_oben = NA_real_, p_tukey = NA_real_
    ))
  }

  ratio_spalte <- intersect(c("ratio", "rate.ratio", "odds.ratio"), names(x))[1]
  differenz_spalte <- intersect(c("estimate", "difference"), names(x))[1]
  unten <- intersect(c("asymp.LCL", "lower.CL"), names(x))[1]
  oben <- intersect(c("asymp.UCL", "upper.CL"), names(x))[1]

  if (length(unten) == 0 || length(oben) == 0) {
    return(data.frame(
      effektmass = "Konfidenzintervall nicht erkannt",
      schaetzwert_elstar_vs_kasseler = NA_real_,
      ci_unten = NA_real_, ci_oben = NA_real_, p_tukey = x$p.value[idx]
    ))
  }

  ci_u <- x[[unten]][idx]
  ci_o <- x[[oben]][idx]

  # Beim Negativ-Binomial-Modell werden Paarvergleiche als Verhaeltnis
  # ausgegeben. Fuer component = "cmean" des nullgestutzten Modells liefert
  # emmeans dagegen eine Differenz der bedingten Mittelwerte. Beide Effektmasse
  # werden deshalb getrennt erkannt und einheitlich als Elstar gegen Kasseler
  # Renette orientiert.
  if (length(ratio_spalte) > 0 && !is.na(ratio_spalte)) {
    wert <- x[[ratio_spalte]][idx]
    effektmass <- "Verhaeltnis Elstar/Kasseler"

    if (grepl("^Kasseler Renette", x$contrast[idx])) {
      wert <- 1 / wert
      alt_u <- ci_u
      ci_u <- 1 / ci_o
      ci_o <- 1 / alt_u
    }
  } else if (length(differenz_spalte) > 0 && !is.na(differenz_spalte)) {
    wert <- x[[differenz_spalte]][idx]
    effektmass <- "Differenz Elstar-Kasseler"

    if (grepl("^Kasseler Renette", x$contrast[idx])) {
      wert <- -wert
      alt_u <- ci_u
      ci_u <- -ci_o
      ci_o <- -alt_u
    }
  } else {
    return(data.frame(
      effektmass = "Effektspalte nicht erkannt",
      schaetzwert_elstar_vs_kasseler = NA_real_,
      ci_unten = NA_real_, ci_oben = NA_real_, p_tukey = x$p.value[idx]
    ))
  }

  data.frame(
    effektmass = effektmass,
    schaetzwert_elstar_vs_kasseler = wert,
    ci_unten = ci_u, ci_oben = ci_o,
    p_tukey = x$p.value[idx]
  )
}


# 5. Modelle: alle Reiser und nur angenommene Reiser ------------------------

analysen <- list(
  list(
    name = "Alle 300 Reiser (Negativ-Binomial)",
    daten = endpunkt45,
    familie = nbinom2(link = "log"),
    component = "cond"
  ),
  list(
    name = "Nur angenommene Reiser (nullgestutztes Poisson)",
    daten = positive_reiser,
    familie = truncated_poisson(link = "log"),
    component = "cmean"
  )
)

hauptaussagen <- list()
diagnostik <- list()
tukey_tabellen <- list()
modellmittel <- list()
modelle <- list()

for (analyse in analysen) {
  formeln <- list(
    Fest = list(
      voll = anzahl_frassstellen_kumulativ ~
        apfelsorte + flaeche_id + durchmesser_01cm + (1 | strauss_id),
      reduziert = anzahl_frassstellen_kumulativ ~
        flaeche_id + durchmesser_01cm + (1 | strauss_id)
    ),
    Zufaellig_verschachtelt = list(
      voll = anzahl_frassstellen_kumulativ ~
        apfelsorte + durchmesser_01cm + (1 | flaeche_id / strauss_id),
      reduziert = anzahl_frassstellen_kumulativ ~
        durchmesser_01cm + (1 | flaeche_id / strauss_id)
    )
  )

  for (struktur in names(formeln)) {
    fit_voll <- fit_tmb_sicher(
      formeln[[struktur]]$voll, analyse$daten, analyse$familie
    )
    fit_reduziert <- fit_tmb_sicher(
      formeln[[struktur]]$reduziert, analyse$daten, analyse$familie
    )

    diagnostik[[length(diagnostik) + 1]] <- diagnostik_tmb(
      fit_voll, analyse$name, struktur
    )
    schluessel <- paste(analyse$name, struktur, sep = "__")
    modelle[[schluessel]] <- list(voll = fit_voll$modell,
                                  reduziert = fit_reduziert$modell)

    if (is.null(fit_voll$modell) || is.null(fit_reduziert$modell)) {
      hauptaussagen[[length(hauptaussagen) + 1]] <- data.frame(
        analyse = analyse$name, flaechenstruktur = struktur,
        n_reiser = nrow(analyse$daten), AIC = NA_real_,
        globaler_p_wert_apfelsorte = NA_real_,
        effektmass_elstar_kasseler = "Modell nicht geschaetzt",
        schaetzwert_elstar_vs_kasseler = NA_real_, ci_unten = NA_real_,
        ci_oben = NA_real_, p_tukey_elstar_kasseler = NA_real_
      )
      next
    }

    test_sorte <- anova(fit_reduziert$modell, fit_voll$modell, test = "Chisq")
    emm_link <- emmeans(
      fit_voll$modell, ~ apfelsorte, component = analyse$component
    )
    paare <- pairs(emm_link, adjust = "tukey")
    ek <- extrahiere_elstar_kasseler(paare)

    hauptaussagen[[length(hauptaussagen) + 1]] <- data.frame(
      analyse = analyse$name,
      flaechenstruktur = struktur,
      n_reiser = nrow(analyse$daten),
      AIC = AIC(fit_voll$modell),
      globaler_p_wert_apfelsorte = p_lrt(test_sorte),
      effektmass_elstar_kasseler = ek$effektmass,
      schaetzwert_elstar_vs_kasseler =
        ek$schaetzwert_elstar_vs_kasseler,
      ci_unten = ek$ci_unten,
      ci_oben = ek$ci_oben,
      p_tukey_elstar_kasseler = ek$p_tukey
    )

    tukey_df <- as.data.frame(
      summary(paare, type = "response", infer = c(TRUE, TRUE))
    )
    tukey_df$analyse <- analyse$name
    tukey_df$flaechenstruktur <- struktur
    tukey_tabellen[[length(tukey_tabellen) + 1]] <- tukey_df

    mittel_df <- as.data.frame(
      summary(
        emmeans(
          fit_voll$modell, ~ apfelsorte,
          component = analyse$component, type = "response"
        ),
        infer = c(TRUE, TRUE)
      )
    )
    mittel_df$analyse <- analyse$name
    mittel_df$flaechenstruktur <- struktur
    modellmittel[[length(modellmittel) + 1]] <- mittel_df
  }
}

hauptaussagen <- bind_rows(hauptaussagen)
diagnostik <- bind_rows(diagnostik)
tukey_tabellen <- bind_rows(tukey_tabellen)
modellmittel <- bind_rows(modellmittel)


# 6. Ergebnisse speichern ---------------------------------------------------

write.csv2(hauptaussagen,
           file.path(ausgabeordner, "01_Vergleich_Hauptaussagen.csv"),
           row.names = FALSE)
write.csv2(diagnostik,
           file.path(ausgabeordner, "02_Modell_Diagnostik.csv"),
           row.names = FALSE)
write.csv2(tukey_tabellen,
           file.path(ausgabeordner, "03_Tukey_alle_Varianten.csv"),
           row.names = FALSE)
write.csv2(modellmittel,
           file.path(ausgabeordner, "04_Modelladjustierte_Mittelwerte.csv"),
           row.names = FALSE)

capture.output(
  {
    cat("VERGLEICH DER FLAECHENSTRUKTUR: FRASSSTELLENZAHL\n")
    cat("=================================================\n\n")
    print(hauptaussagen)
    cat("\nMODELLDIAGNOSTIK\n")
    print(diagnostik)
    for (name in names(modelle)) {
      cat("\n\n", paste(rep("-", 78), collapse = ""), "\n", sep = "")
      cat(name, "\n")
      if (!is.null(modelle[[name]]$voll)) {
        print(summary(modelle[[name]]$voll))
        cat("\nGlobaler Sortentest:\n")
        print(anova(modelle[[name]]$reduziert,
                    modelle[[name]]$voll, test = "Chisq"))
      } else {
        cat("Modell konnte nicht geschaetzt werden.\n")
      }
    }
  },
  file = file.path(ausgabeordner, "05_Vollstaendige_Modellausgaben.txt")
)

writeLines(
  c(
    "VERGLEICH FESTE GEGEN ZUFAELLIGE FLAECHE: FRASSSTELLENZAHL",
    "============================================================",
    "",
    "Die Modellfamilien wurden nicht erneut anhand verschiedener Daten gewaehlt:",
    "- alle Reiser: Negativ-Binomial,",
    "- nur angenommene Reiser: nullgestutztes/trunkiertes Poisson.",
    "",
    "Verglichen wird nur die Behandlung der Flaeche.",
    "Beim Modell nur angenommener Reiser bezeichnet component = 'cmean' den",
    "Mittelwert der nullgestutzten Verteilung; er kann daher nicht unter 1 liegen.",
    "Bei nur drei Flaechen kann die Flaechenvarianz instabil oder nahe null sein.",
    "Die Strauss-IDs wurden als flaechenuebergreifend eindeutig geprueft."
  ),
  file.path(ausgabeordner, "00_Lesehinweis.txt")
)

capture.output(sessionInfo(), file = file.path(ausgabeordner, "R_SessionInfo.txt"))
message("Analyse abgeschlossen.")
message("Ergebnisse liegen in: ", ausgabeordner)
