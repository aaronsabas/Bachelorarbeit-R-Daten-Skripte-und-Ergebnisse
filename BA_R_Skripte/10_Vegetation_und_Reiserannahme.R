# ============================================================================
# BACHELORARBEIT: VEGETATION, FELDRAND UND ANNAHME DER STECKREISER
# ============================================================================
#
# Dieses Skript untersucht folgende Fragen:
#
# 1. Steht die Zusammensetzung der Bodenschicht mit der Annahme bis Tag 45
#    in Zusammenhang?
#    - Gräser und Grasartige
#    - Kräuter und bodennahe Sträucher
#    - Totholz
#    - kein Bewuchs
#
# 2. Steht die Deckung der Baumschicht separat mit der Annahme in Zusammenhang?
#
# 3. Wie unterscheiden sich die beobachteten Annahmeraten der beiden
#    Wald-Feld-Grenzen und der Waldfläche?
#
# 4. Gibt es explorative Zusammenhänge mit bestimmten Vegetationsarten,
#    deren Deckung oder deren Höhe?
#
# WICHTIGE INTERPRETATIONSGRENZEN
# --------------------------------
# - Zielvariable ist die Annahme bis Tag 45 (Fraßstufe > 0: ja/nein).
# - Die Auswertung untersucht Zusammenhänge, keine sichere Kausalwirkung.
# - F1 und F2 sind Wald-Feld-Grenzen, F3 ist eine Waldfläche. Es gibt damit
#   nur drei Flächen und nur eine Waldfläche. Ein allgemeiner Habitateffekt
#   "Feldrand gegen Wald" kann deshalb nicht inferenzstatistisch von einem
#   Effekt der konkreten Fläche getrennt werden. Der Habitatvergleich wird
#   ausschließlich deskriptiv ausgegeben.
# - Die Vegetationsaufnahmen erfolgten nach dem gemeinsamen Endpunkt Tag 45.
#   Die dokumentierte Vegetation wird als repräsentative Beschreibung der
#   Bedingungen während des Versuchs behandelt. Für F2 gilt dabei die
#   fachliche Festlegung, dass sich die Aufnahme gezielt an der noch
#   vorhandenen, nicht gemähten Vegetation orientierte. F2 wird deshalb ohne
#   Sonderbehandlung vollständig in die Vegetationsmodelle einbezogen.
# - Elstar stand immer in der Mitte des Straußes. Sorte und Position sind
#   daher nicht vollständig trennbar. Das betrifft die Interpretation des
#   Sorteneffekts, nicht die korrekte Berücksichtigung des Straußes als Gruppe.
# - Alle 300 Analyse-Durchmesser werden verwendet. Die 11 durch Sortenmittel
#   ergänzten Werte werden wie vereinbart wie gemessene Werte behandelt.
#
# BEDIENUNG
# ---------
# 1. Diese Datei in RStudio öffnen.
# 2. Oben rechts im Skriptfenster auf "Source" klicken.
# 3. Die Datei BA_Datensatz_R_Master_aktualisiert.xlsx auswählen.
# 4. Nach Abschluss liegt neben der Exceldatei der Ordner
#    "R_Ergebnisse_Vegetation_aktualisiert".
#
# Offizielle Dokumentationen:
# https://lme4.github.io/lme4/reference/glmer.html
# https://rvlenth.github.io/emmeans/reference/emmeans.html
# https://stat.ethz.ch/R-manual/R-devel/library/stats/html/p.adjust.html
# ============================================================================


# 0. Benötigte Pakete installieren und laden -------------------------------

pakete <- c(
  "readxl",
  "dplyr",
  "tidyr",
  "ggplot2",
  "lme4",
  "emmeans"
)

fehlende_pakete <- pakete[
  !vapply(pakete, requireNamespace, logical(1), quietly = TRUE)
]

if (length(fehlende_pakete) > 0) {
  install.packages(
    fehlende_pakete,
    repos = "https://cloud.r-project.org",
    dependencies = TRUE
  )
}

invisible(
  lapply(
    pakete,
    library,
    character.only = TRUE
  )
)

options(
  stringsAsFactors = FALSE,
  scipen = 999
)


# 1. Masterdatei auswählen und Ausgabeordner anlegen -----------------------

datei <- file.choose()

if (!file.exists(datei)) {
  stop("Die ausgewählte Masterdatei wurde nicht gefunden.")
}

ausgabeordner <- file.path(
  dirname(datei),
  "R_Ergebnisse_Vegetation_aktualisiert"
)

dir.create(
  ausgabeordner,
  showWarnings = FALSE,
  recursive = TRUE
)

message("Masterdatei: ", datei)
message("Ausgabeordner: ", ausgabeordner)


# 2. Hilfsfunktionen --------------------------------------------------------

schreibe_csv <- function(daten, dateiname) {
  write.csv2(
    daten,
    file.path(ausgabeordner, dateiname),
    row.names = FALSE,
    na = "NA",
    fileEncoding = "UTF-8"
  )
}

pruefe_spalten <- function(daten, spalten, tabellenname) {
  fehlen <- setdiff(spalten, names(daten))

  if (length(fehlen) > 0) {
    stop(
      "Im Blatt ",
      tabellenname,
      " fehlen folgende benötigte Spalten: ",
      paste(fehlen, collapse = ", ")
    )
  }
}

formatiere_p <- function(p) {
  if (length(p) == 0 || is.na(p)) return("NA")
  if (p < 0.0001) return(format(p, scientific = TRUE, digits = 3))
  format(round(p, 4), nsmall = 4, decimal.mark = ",")
}

formatiere_zahl <- function(x, stellen = 2) {
  if (length(x) == 0 || is.na(x)) return("NA")
  format(
    round(x, stellen),
    nsmall = stellen,
    decimal.mark = ","
  )
}

modell_diagnostik <- list()

fit_glmer_sicher <- function(formel, daten, modellname) {
  warnungen <- character()

  modell <- withCallingHandlers(
    tryCatch(
      lme4::glmer(
        formula = formel,
        data = daten,
        family = binomial(link = "logit"),
        control = lme4::glmerControl(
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

  if (inherits(modell, "error")) {
    modell_diagnostik[[length(modell_diagnostik) + 1]] <<- data.frame(
      modell = modellname,
      n_beobachtungen = nrow(daten),
      n_straeusse = dplyr::n_distinct(daten$strauss_id),
      erfolgreich = FALSE,
      singulaer = NA,
      konvergenzmeldung = conditionMessage(modell),
      warnungen = paste(unique(warnungen), collapse = " | "),
      stringsAsFactors = FALSE
    )

    return(NULL)
  }

  konvergenz <- modell@optinfo$conv$lme4$messages
  konvergenz_text <- if (is.null(konvergenz)) {
    "keine"
  } else {
    paste(konvergenz, collapse = " | ")
  }

  modell_diagnostik[[length(modell_diagnostik) + 1]] <<- data.frame(
    modell = modellname,
    n_beobachtungen = stats::nobs(modell),
    n_straeusse = dplyr::n_distinct(daten$strauss_id),
    erfolgreich = TRUE,
    singulaer = lme4::isSingular(modell, tol = 1e-4),
    konvergenzmeldung = konvergenz_text,
    warnungen = paste(unique(warnungen), collapse = " | "),
    stringsAsFactors = FALSE
  )

  modell
}

lrt_ergebnis <- function(modell_ohne, modell_mit, bezeichnung) {
  if (is.null(modell_ohne) || is.null(modell_mit)) {
    return(data.frame(
      test = bezeichnung,
      chisq = NA_real_,
      df = NA_real_,
      p_wert = NA_real_,
      stringsAsFactors = FALSE
    ))
  }

  vergleich <- stats::anova(
    modell_ohne,
    modell_mit,
    test = "Chisq"
  )

  data.frame(
    test = bezeichnung,
    chisq = vergleich$Chisq[2],
    df = vergleich$Df[2],
    p_wert = vergleich$`Pr(>Chisq)`[2],
    stringsAsFactors = FALSE
  )
}

extrahiere_term <- function(modell, term) {
  if (is.null(modell)) {
    return(data.frame(
      term = term,
      beta = NA_real_,
      standardfehler = NA_real_,
      z_wert = NA_real_,
      p_wert = NA_real_,
      odds_ratio = NA_real_,
      ci_unten = NA_real_,
      ci_oben = NA_real_,
      stringsAsFactors = FALSE
    ))
  }

  koeffizienten <- summary(modell)$coefficients

  if (!term %in% rownames(koeffizienten)) {
    return(data.frame(
      term = term,
      beta = NA_real_,
      standardfehler = NA_real_,
      z_wert = NA_real_,
      p_wert = NA_real_,
      odds_ratio = NA_real_,
      ci_unten = NA_real_,
      ci_oben = NA_real_,
      stringsAsFactors = FALSE
    ))
  }

  beta <- koeffizienten[term, "Estimate"]
  standardfehler <- koeffizienten[term, "Std. Error"]

  data.frame(
    term = term,
    beta = beta,
    standardfehler = standardfehler,
    z_wert = koeffizienten[term, "z value"],
    p_wert = koeffizienten[term, "Pr(>|z|)"],
    odds_ratio = exp(beta),
    ci_unten = exp(beta - 1.96 * standardfehler),
    ci_oben = exp(beta + 1.96 * standardfehler),
    stringsAsFactors = FALSE
  )
}

standardisiere_emmeans <- function(emm_tabelle, x_name, x_faktor = 1) {
  prob_spalte <- intersect(
    c("prob", "response", "emmean"),
    names(emm_tabelle)
  )[1]

  unten_spalte <- grep(
    "LCL$|lower.CL$",
    names(emm_tabelle),
    value = TRUE
  )[1]

  oben_spalte <- grep(
    "UCL$|upper.CL$",
    names(emm_tabelle),
    value = TRUE
  )[1]

  if (
    is.na(prob_spalte) ||
      is.na(unten_spalte) ||
      is.na(oben_spalte)
  ) {
    stop("Die Vorhersagespalten von emmeans konnten nicht erkannt werden.")
  }

  data.frame(
    x = emm_tabelle[[x_name]] * x_faktor,
    wahrscheinlich = emm_tabelle[[prob_spalte]],
    ci_unten = emm_tabelle[[unten_spalte]],
    ci_oben = emm_tabelle[[oben_spalte]],
    stringsAsFactors = FALSE
  )
}

komponenten_kontraste <- function(modell) {
  komponenten <- c(
    "Gras",
    "Kraeuter_und_Straeucher",
    "Totholz",
    "Kein_Bewuchs"
  )

  term_zu_komponente <- c(
    Gras = "deckung_gras_5pp",
    Kraeuter_und_Straeucher = NA_character_,
    Totholz = "totholz_5pp",
    Kein_Bewuchs = "kein_bewuchs_5pp"
  )

  paare <- utils::combn(komponenten, 2, simplify = FALSE)

  if (is.null(modell)) {
    return(data.frame(
      komponente_hinzu = character(),
      komponente_ersetzt = character(),
      interpretation = character(),
      beta = numeric(),
      standardfehler = numeric(),
      z_wert = numeric(),
      p_wert = numeric(),
      odds_ratio = numeric(),
      ci_unten = numeric(),
      ci_oben = numeric(),
      p_bh = numeric(),
      richtung = character(),
      stringsAsFactors = FALSE
    ))
  }

  beta <- lme4::fixef(modell)
  kovarianz <- as.matrix(stats::vcov(modell))

  ergebnisse <- lapply(paare, function(paar) {
    hinzu <- paar[1]
    ersetzt <- paar[2]
    kontrast <- rep(0, length(beta))
    names(kontrast) <- names(beta)

    term_hinzu <- term_zu_komponente[[hinzu]]
    term_ersetzt <- term_zu_komponente[[ersetzt]]

    if (!is.na(term_hinzu)) kontrast[term_hinzu] <- 1
    if (!is.na(term_ersetzt)) kontrast[term_ersetzt] <- -1

    schaetzer <- sum(kontrast * beta)
    standardfehler <- sqrt(
      as.numeric(
        t(kontrast) %*% kovarianz %*% kontrast
      )
    )
    z_wert <- schaetzer / standardfehler
    p_wert <- 2 * stats::pnorm(abs(z_wert), lower.tail = FALSE)

    data.frame(
      komponente_hinzu = hinzu,
      komponente_ersetzt = ersetzt,
      interpretation = paste0(
        "5 Prozentpunkte ",
        ersetzt,
        " werden durch ",
        hinzu,
        " ersetzt"
      ),
      beta = schaetzer,
      standardfehler = standardfehler,
      z_wert = z_wert,
      p_wert = p_wert,
      odds_ratio = exp(schaetzer),
      ci_unten = exp(schaetzer - 1.96 * standardfehler),
      ci_oben = exp(schaetzer + 1.96 * standardfehler),
      stringsAsFactors = FALSE
    )
  })

  ergebnisse <- dplyr::bind_rows(ergebnisse)
  ergebnisse$p_bh <- stats::p.adjust(ergebnisse$p_wert, method = "BH")
  ergebnisse$richtung <- dplyr::case_when(
    ergebnisse$odds_ratio > 1 ~ "höhere Annahmechance",
    ergebnisse$odds_ratio < 1 ~ "niedrigere Annahmechance",
    TRUE ~ "keine Richtungsänderung"
  )

  ergebnisse
}


# 3. Daten aus der Masterdatei einlesen ------------------------------------

flaechen <- readxl::read_excel(
  datei,
  sheet = "02_Flaechen"
)

reiser <- readxl::read_excel(
  datei,
  sheet = "04_Reiser"
)

frass <- readxl::read_excel(
  datei,
  sheet = "05_Frass_long"
)

vegetation <- readxl::read_excel(
  datei,
  sheet = "06_Vegetation"
)

arten <- readxl::read_excel(
  datei,
  sheet = "07_Veg_Arten"
)

pruefe_spalten(
  flaechen,
  c("flaeche_id", "standort", "lage", "monitoring_ende", "ende_grund"),
  "02_Flaechen"
)

pruefe_spalten(
  reiser,
  c(
    "reiser_id",
    "strauss_id",
    "apfelsorte",
    "durchmesser_cm_analyse",
    "durchmesser_status"
  ),
  "04_Reiser"
)

pruefe_spalten(
  frass,
  c(
    "reiser_id",
    "strauss_id",
    "flaeche_id",
    "tage_seit_ausbringung",
    "frassstufe_reiser"
  ),
  "05_Frass_long"
)

pruefe_spalten(
  vegetation,
  c(
    "strauss_id",
    "flaeche_id",
    "aufnahmedatum",
    "deckung_baumschicht_prozent",
    "deckung_gras_prozent",
    "deckung_kraeuter_straeucher_prozent",
    "totholz_prozent",
    "kein_bewuchs_prozent",
    "bodenschicht_summe_prozent"
  ),
  "06_Vegetation"
)

pruefe_spalten(
  arten,
  c(
    "strauss_id",
    "flaeche_id",
    "schicht",
    "deutscher_artname",
    "wissenschaftlicher_artname",
    "deckung_prozent",
    "deckungsklasse",
    "mittlere_hoehe_m"
  ),
  "07_Veg_Arten"
)


# 4. Gemeinsamen Datensatz für Tag 45 erstellen ----------------------------

sortenfolge <- c(
  "Cox Orange",
  "Kasseler Renette",
  "Holsteiner Cox",
  "Edelborsdorfer",
  "Elstar"
)

flaechen <- flaechen |>
  dplyr::mutate(
    habitat = dplyr::case_when(
      grepl("Wald-Feld", lage, ignore.case = TRUE) ~ "Wald-Feld-Grenze",
      grepl("Waldfläche", lage, ignore.case = TRUE) ~ "Waldfläche",
      TRUE ~ as.character(lage)
    )
  )

reiser_analyse <- reiser |>
  dplyr::transmute(
    reiser_id,
    durchmesser_cm_verwendet = as.numeric(durchmesser_cm_analyse),
    durchmesser_status
  )

endpunkt45 <- frass |>
  dplyr::filter(tage_seit_ausbringung == 45) |>
  dplyr::select(
    reiser_id,
    strauss_id,
    flaeche_id,
    reihe_id,
    apfelsorte,
    frassstufe_reiser
  ) |>
  dplyr::left_join(
    reiser_analyse,
    by = "reiser_id"
  ) |>
  dplyr::left_join(
    vegetation |>
      dplyr::select(
        strauss_id,
        aufnahmedatum,
        deckung_baumschicht_prozent,
        deckung_gras_prozent,
        deckung_kraeuter_straeucher_prozent,
        totholz_prozent,
        kein_bewuchs_prozent,
        bodenschicht_summe_prozent,
        entfernung_schlagabraumwall_m
      ),
    by = "strauss_id"
  ) |>
  dplyr::left_join(
    flaechen |>
      dplyr::select(
        flaeche_id,
        standort,
        lage,
        habitat,
        monitoring_ende,
        ende_grund
      ),
    by = "flaeche_id"
  ) |>
  dplyr::mutate(
    angenommen = as.integer(frassstufe_reiser > 0),
    apfelsorte = factor(apfelsorte, levels = sortenfolge),
    flaeche_id = factor(flaeche_id, levels = c("F1", "F2", "F3")),
    habitat = factor(
      habitat,
      levels = c("Wald-Feld-Grenze", "Waldfläche")
    ),
    durchmesser_01cm = durchmesser_cm_verwendet / 0.1,
    deckung_gras_5pp = deckung_gras_prozent / 5,
    deckung_kraeuter_5pp = deckung_kraeuter_straeucher_prozent / 5,
    totholz_5pp = totholz_prozent / 5,
    kein_bewuchs_5pp = kein_bewuchs_prozent / 5,
    baumschicht_5pp = deckung_baumschicht_prozent / 5
  )


# 5. Automatische Datenprüfungen -------------------------------------------

if (nrow(endpunkt45) != 300) {
  stop("Der Datensatz für Tag 45 enthält nicht genau 300 Reiser.")
}

if (dplyr::n_distinct(endpunkt45$reiser_id) != 300) {
  stop("Im Datensatz für Tag 45 sind Reiser-IDs doppelt oder fehlen.")
}

if (dplyr::n_distinct(endpunkt45$strauss_id) != 60) {
  stop("Im Datensatz für Tag 45 wurden nicht genau 60 Sträuße gefunden.")
}

reiser_je_strauss <- endpunkt45 |>
  dplyr::count(strauss_id, name = "n_reiser")

if (any(reiser_je_strauss$n_reiser != 5)) {
  stop("Mindestens ein Strauß enthält an Tag 45 nicht genau fünf Reiser.")
}

if (any(is.na(endpunkt45$durchmesser_cm_verwendet))) {
  stop("Mindestens ein Analyse-Durchmesser fehlt.")
}

deckungsvariablen <- c(
  "deckung_gras_prozent",
  "deckung_kraeuter_straeucher_prozent",
  "totholz_prozent",
  "kein_bewuchs_prozent"
)

if (any(is.na(endpunkt45[, deckungsvariablen]))) {
  stop("Mindestens ein Deckungswert der Bodenschicht fehlt.")
}

bodensumme_berechnet <- rowSums(
  as.data.frame(endpunkt45[, deckungsvariablen])
)

if (any(abs(bodensumme_berechnet - 100) > 0.001)) {
  stop(
    "Gras + Kräuter/Sträucher + Totholz + kein Bewuchs ergeben nicht überall 100 %."
  )
}

if (any(abs(endpunkt45$bodenschicht_summe_prozent - 100) > 0.001)) {
  stop("Die dokumentierte Bodenschichtsumme ist nicht überall 100 %.")
}

if (
  any(
    arten$deckungsklasse == "unter_5" & !is.na(arten$deckung_prozent),
    na.rm = TRUE
  )
) {
  stop(
    "Mindestens eine Art der Klasse unter_5 besitzt fälschlich einen numerischen Deckungswert."
  )
}

anzahl_imputiert <- sum(reiser$durchmesser_status == "imputiert", na.rm = TRUE)

if (anzahl_imputiert != 11) {
  warning(
    "Es wurden ",
    anzahl_imputiert,
    " statt der erwarteten 11 imputierten Durchmesser gefunden."
  )
}


# 6. Deskriptive Tabellen --------------------------------------------------

strauss_daten <- endpunkt45 |>
  dplyr::group_by(
    strauss_id,
    flaeche_id,
    standort,
    habitat
  ) |>
  dplyr::summarise(
    n_reiser = dplyr::n(),
    n_angenommen = sum(angenommen),
    annahmerate = mean(angenommen),
    mittlerer_durchmesser_cm = mean(durchmesser_cm_verwendet),
    deckung_baumschicht_prozent = dplyr::first(
      deckung_baumschicht_prozent
    ),
    deckung_gras_prozent = dplyr::first(deckung_gras_prozent),
    deckung_kraeuter_straeucher_prozent = dplyr::first(
      deckung_kraeuter_straeucher_prozent
    ),
    totholz_prozent = dplyr::first(totholz_prozent),
    kein_bewuchs_prozent = dplyr::first(kein_bewuchs_prozent),
    aufnahmedatum = dplyr::first(aufnahmedatum),
    .groups = "drop"
  )

flaechen_deskriptiv <- endpunkt45 |>
  dplyr::group_by(
    flaeche_id,
    standort,
    habitat
  ) |>
  dplyr::summarise(
    n_reiser = dplyr::n(),
    n_angenommen = sum(angenommen),
    annahmerate = mean(angenommen),
    mittlere_baumschicht_prozent = mean(deckung_baumschicht_prozent),
    mittlere_grasdeckung_prozent = mean(deckung_gras_prozent),
    mittlere_kraeuterdeckung_prozent = mean(
      deckung_kraeuter_straeucher_prozent
    ),
    mittleres_totholz_prozent = mean(totholz_prozent),
    mittlerer_anteil_kein_bewuchs_prozent = mean(kein_bewuchs_prozent),
    .groups = "drop"
  )

habitat_deskriptiv <- endpunkt45 |>
  dplyr::group_by(habitat) |>
  dplyr::summarise(
    n_flaechen = dplyr::n_distinct(flaeche_id),
    n_reiser = dplyr::n(),
    n_angenommen = sum(angenommen),
    annahmerate = mean(angenommen),
    .groups = "drop"
  )

deckung_nicht_null <- strauss_daten |>
  dplyr::summarise(
    straeusse_gesamt = dplyr::n(),
    gras_groesser_null = sum(deckung_gras_prozent > 0),
    kraeuter_groesser_null = sum(
      deckung_kraeuter_straeucher_prozent > 0
    ),
    totholz_groesser_null = sum(totholz_prozent > 0),
    kein_bewuchs_groesser_null = sum(kein_bewuchs_prozent > 0),
    baumschicht_groesser_null = sum(deckung_baumschicht_prozent > 0)
  )

korrelation_deckungen <- stats::cor(
  as.data.frame(strauss_daten[, c(
    "deckung_gras_prozent",
    "deckung_kraeuter_straeucher_prozent",
    "totholz_prozent",
    "kein_bewuchs_prozent",
    "deckung_baumschicht_prozent"
  )]),
  use = "pairwise.complete.obs"
)

korrelation_deckungen <- data.frame(
  variable = rownames(korrelation_deckungen),
  korrelation_deckungen,
  row.names = NULL,
  check.names = FALSE
)

schreibe_csv(
  endpunkt45,
  "Datensatz_Tag45_mit_Vegetation.csv"
)

schreibe_csv(
  strauss_daten,
  "Tabelle_Annahmerate_und_Deckung_je_Strauss.csv"
)

schreibe_csv(
  flaechen_deskriptiv,
  "Tabelle_Flaechen_und_Habitat_deskriptiv.csv"
)

schreibe_csv(
  habitat_deskriptiv,
  "Tabelle_Habitat_deskriptiv.csv"
)

schreibe_csv(
  deckung_nicht_null,
  "Tabelle_Deckung_Nullwerte.csv"
)

schreibe_csv(
  korrelation_deckungen,
  "Tabelle_Korrelationen_Deckungsgrade.csv"
)


# 7. Grundmodell ohne Vegetationsvariablen ---------------------------------

# Fläche ist ein fester Effekt, weil nur drei konkrete Flächen vorliegen.
# Der zufällige Straußeffekt berücksichtigt, dass die fünf Reiser eines
# Straußes gemeinsamen lokalen Bedingungen ausgesetzt waren.

formel_grundmodell <- stats::as.formula(
  "angenommen ~ apfelsorte + flaeche_id + durchmesser_01cm + (1 | strauss_id)"
)

modell_grund <- fit_glmer_sicher(
  formel_grundmodell,
  endpunkt45,
  "Grundmodell_ohne_Vegetation"
)

if (is.null(modell_grund)) {
  stop("Das Grundmodell konnte nicht geschätzt werden.")
}


# 8. Hauptanalyse: Zusammensetzung der Bodenschicht ------------------------

# Die vier Bodenkategorien ergeben exakt 100 %. Deshalb dürfen nicht alle
# vier Werte zusammen mit einem Achsenabschnitt in dasselbe Modell aufgenommen
# werden. Kräuter/Sträucher dienen hier als Referenzkomponente.
# Die Effekte werden passend zum Erfassungsraster je 5 Prozentpunkte angegeben.
# Eine andere reine Skalierung, etwa je 10 Prozentpunkte, würde die p-Werte
# und Signifikanzentscheidungen nicht ändern, sondern nur die Bezugsgröße des
# ausgegebenen Odds Ratios.
#
# Beispiel:
# Der Koeffizient deckung_gras_5pp bedeutet eine Verschiebung von
# 5 Prozentpunkten Kräuter/Sträucher zu 5 Prozentpunkten Gras, während
# Totholz und kein Bewuchs konstant bleiben.

formel_boden <- stats::as.formula(
  paste(
    "angenommen ~ apfelsorte + flaeche_id + durchmesser_01cm +",
    "deckung_gras_5pp + totholz_5pp + kein_bewuchs_5pp +",
    "(1 | strauss_id)"
  )
)

modell_boden <- fit_glmer_sicher(
  formel_boden,
  endpunkt45,
  "Bodenzusammensetzung_alle_Flaechen"
)

if (is.null(modell_boden)) {
  schreibe_csv(
    dplyr::bind_rows(modell_diagnostik),
    "Modell_Diagnostik_bis_Fehler.csv"
  )
  stop(
    paste(
      "Das Hauptmodell zur Bodenzusammensetzung konnte nicht geschätzt werden.",
      "Bitte die Datei Modell_Diagnostik_bis_Fehler.csv prüfen."
    )
  )
}

test_boden_global <- lrt_ergebnis(
  modell_grund,
  modell_boden,
  "Globaler Test der Bodenzusammensetzung"
)

kontraste_boden <- komponenten_kontraste(modell_boden)

if (nrow(kontraste_boden) > 0) {
  kontraste_boden$datenbasis <- "alle drei Flächen"
  kontraste_boden$hinweis_sparse <- ifelse(
    kontraste_boden$komponente_hinzu %in% c("Totholz", "Kein_Bewuchs") |
      kontraste_boden$komponente_ersetzt %in% c("Totholz", "Kein_Bewuchs"),
    paste0(
      "vorsichtig interpretieren: Totholz und kein Bewuchs kommen jeweils ",
      "nur in wenigen Sträußen mit Werten > 0 vor"
    ),
    ""
  )
}

schreibe_csv(
  test_boden_global,
  "Ergebnis_Bodenzusammensetzung_global.csv"
)

schreibe_csv(
  kontraste_boden,
  "Ergebnis_Bodenzusammensetzung_Austausch_5pp.csv"
)


# 9. Baumschicht separat ---------------------------------------------------

formel_baumschicht <- stats::as.formula(
  paste(
    "angenommen ~ apfelsorte + flaeche_id + durchmesser_01cm +",
    "baumschicht_5pp + (1 | strauss_id)"
  )
)

modell_baumschicht <- fit_glmer_sicher(
  formel_baumschicht,
  endpunkt45,
  "Baumschicht_alle_Flaechen"
)

test_baumschicht <- lrt_ergebnis(
  modell_grund,
  modell_baumschicht,
  "Deckung der Baumschicht"
)

ergebnis_baumschicht <- extrahiere_term(
  modell_baumschicht,
  "baumschicht_5pp"
) |>
  dplyr::mutate(
    effekt_einheit = "pro 5 Prozentpunkte mehr Baumschicht",
    p_global_lrt = test_baumschicht$p_wert[1],
    interpretation = dplyr::case_when(
      odds_ratio > 1 ~ "höhere Annahmechance",
      odds_ratio < 1 ~ "niedrigere Annahmechance",
      TRUE ~ "keine Richtungsänderung"
    )
  )

schreibe_csv(
  ergebnis_baumschicht,
  "Ergebnis_Baumschicht.csv"
)


# 10. Modelladjustierte Abbildungen der Deckungsgrade ----------------------

vorhersage_gras <- tryCatch(
  {
    gras_werte <- seq(
      min(endpunkt45$deckung_gras_5pp),
      max(endpunkt45$deckung_gras_5pp),
      length.out = 50
    )

    emm <- emmeans::emmeans(
      modell_boden,
      specs = "deckung_gras_5pp",
      at = list(
        deckung_gras_5pp = gras_werte,
        totholz_5pp = 0,
        kein_bewuchs_5pp = 0
      ),
      type = "response",
      weights = "equal"
    )

    standardisiere_emmeans(
      as.data.frame(emm),
      "deckung_gras_5pp",
      x_faktor = 5
    )
  },
  error = function(e) NULL
)

if (!is.null(vorhersage_gras)) {
  schreibe_csv(
    vorhersage_gras,
    "Modelladjustierte_Wahrscheinlichkeit_Gras_vs_Kraeuter.csv"
  )

  abbildung_gras <- ggplot2::ggplot() +
    ggplot2::geom_point(
      data = strauss_daten,
      ggplot2::aes(
        x = deckung_gras_prozent,
        y = annahmerate,
        color = flaeche_id
      ),
      alpha = 0.65,
      size = 2
    ) +
    ggplot2::geom_ribbon(
      data = vorhersage_gras,
      ggplot2::aes(
        x = x,
        ymin = ci_unten,
        ymax = ci_oben
      ),
      fill = "#70AD47",
      alpha = 0.20
    ) +
    ggplot2::geom_line(
      data = vorhersage_gras,
      ggplot2::aes(
        x = x,
        y = wahrscheinlich
      ),
      color = "#2E7D32",
      linewidth = 1.2
    ) +
    ggplot2::scale_y_continuous(
      labels = scales::label_percent(accuracy = 1),
      limits = c(0, 1)
    ) +
    ggplot2::labs(
      x = "Grasdeckung der Bodenschicht (%)",
      y = "Annahmerate / modelladjustierte Wahrscheinlichkeit",
      color = "Fläche",
      title = "Gras anstelle von Kräutern/Sträuchern und Annahme bis Tag 45",
      subtitle = paste(
        "Punkte: beobachtete Rate je Strauß; Linie: Modellvorhersage.",
        "Für die Linie sind Totholz und kein Bewuchs auf 0 % gesetzt."
      )
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())

  ggplot2::ggsave(
    file.path(ausgabeordner, "Abbildung_Gras_vs_Kraeuter.png"),
    abbildung_gras,
    width = 19,
    height = 13,
    units = "cm",
    dpi = 300
  )
}

vorhersage_baumschicht <- tryCatch(
  {
    baum_werte <- seq(
      min(endpunkt45$baumschicht_5pp),
      max(endpunkt45$baumschicht_5pp),
      length.out = 50
    )

    emm <- emmeans::emmeans(
      modell_baumschicht,
      specs = "baumschicht_5pp",
      at = list(baumschicht_5pp = baum_werte),
      type = "response",
      weights = "equal"
    )

    standardisiere_emmeans(
      as.data.frame(emm),
      "baumschicht_5pp",
      x_faktor = 5
    )
  },
  error = function(e) NULL
)

if (!is.null(vorhersage_baumschicht)) {
  schreibe_csv(
    vorhersage_baumschicht,
    "Modelladjustierte_Wahrscheinlichkeit_Baumschicht.csv"
  )

  abbildung_baumschicht <- ggplot2::ggplot() +
    ggplot2::geom_point(
      data = strauss_daten,
      ggplot2::aes(
        x = deckung_baumschicht_prozent,
        y = annahmerate,
        color = flaeche_id
      ),
      alpha = 0.65,
      size = 2
    ) +
    ggplot2::geom_ribbon(
      data = vorhersage_baumschicht,
      ggplot2::aes(
        x = x,
        ymin = ci_unten,
        ymax = ci_oben
      ),
      fill = "#4472C4",
      alpha = 0.20
    ) +
    ggplot2::geom_line(
      data = vorhersage_baumschicht,
      ggplot2::aes(
        x = x,
        y = wahrscheinlich
      ),
      color = "#1F4E79",
      linewidth = 1.2
    ) +
    ggplot2::scale_y_continuous(
      labels = scales::label_percent(accuracy = 1),
      limits = c(0, 1)
    ) +
    ggplot2::labs(
      x = "Deckung der Baumschicht (%)",
      y = "Annahmerate / modelladjustierte Wahrscheinlichkeit",
      color = "Fläche",
      title = "Baumschicht und Annahme bis Tag 45",
      subtitle = "Punkte: beobachtete Rate je Strauß; Linie: Modellvorhersage"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())

  ggplot2::ggsave(
    file.path(ausgabeordner, "Abbildung_Baumschicht.png"),
    abbildung_baumschicht,
    width = 19,
    height = 13,
    units = "cm",
    dpi = 300
  )
}

if (nrow(kontraste_boden) > 0) {
  kontraste_plot <- kontraste_boden |>
    dplyr::filter(
      is.finite(odds_ratio),
      is.finite(ci_unten),
      is.finite(ci_oben),
      ci_unten > 0,
      ci_oben > 0
    ) |>
    dplyr::mutate(
      vergleich = paste0(
        komponente_hinzu,
        " statt ",
        komponente_ersetzt
      ),
      signifikant_bh = p_bh < 0.05
    )

  if (nrow(kontraste_plot) > 0) {
    abbildung_kontraste <- ggplot2::ggplot(
      kontraste_plot,
      ggplot2::aes(
        x = odds_ratio,
        y = stats::reorder(vergleich, odds_ratio),
        color = signifikant_bh
      )
    ) +
      ggplot2::geom_vline(
        xintercept = 1,
        linetype = "dashed",
        color = "grey40"
      ) +
      ggplot2::geom_errorbarh(
        ggplot2::aes(xmin = ci_unten, xmax = ci_oben),
        height = 0.15
      ) +
      ggplot2::geom_point(size = 2.8) +
      ggplot2::scale_x_log10() +
      ggplot2::scale_color_manual(
        values = c(`FALSE` = "#555555", `TRUE` = "#C00000"),
        labels = c(`FALSE` = "nein", `TRUE` = "ja")
      ) +
      ggplot2::labs(
        x = "Odds Ratio je Austausch von 5 Prozentpunkten (logarithmische Achse)",
        y = NULL,
        color = "BH-korrigiert\nsignifikant",
        title = "Austausch zwischen den Bodendeckungskategorien",
        subtitle = "Werte über 1 sprechen für eine höhere Annahmechance der zuerst genannten Kategorie"
      ) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(panel.grid.minor = ggplot2::element_blank())

    ggplot2::ggsave(
      file.path(ausgabeordner, "Abbildung_Bodendeckung_Austausch.png"),
      abbildung_kontraste,
      width = 21,
      height = 14,
      units = "cm",
      dpi = 300
    )
  }
}


# 11. Feldrand/Waldfläche ausschließlich deskriptiv -----------------------

abbildung_habitat <- ggplot2::ggplot(
  flaechen_deskriptiv,
  ggplot2::aes(
    x = flaeche_id,
    y = annahmerate,
    fill = habitat
  )
) +
  ggplot2::geom_col(width = 0.70) +
  ggplot2::geom_text(
    ggplot2::aes(
      label = scales::percent(annahmerate, accuracy = 1)
    ),
    vjust = -0.4,
    size = 4
  ) +
  ggplot2::scale_y_continuous(
    labels = scales::label_percent(accuracy = 1),
    limits = c(0, max(flaechen_deskriptiv$annahmerate) + 0.10)
  ) +
  ggplot2::scale_fill_manual(
    values = c(
      "Wald-Feld-Grenze" = "#ED7D31",
      "Waldfläche" = "#70AD47"
    )
  ) +
  ggplot2::labs(
    x = "Untersuchungsfläche",
    y = "Beobachtete Annahmerate bis Tag 45",
    fill = "Lage",
    title = "Annahmerate der drei konkreten Untersuchungsflächen",
    subtitle = paste(
      "Nur deskriptiv: zwei Wald-Feld-Grenzen und eine Waldfläche erlauben",
      "keinen allgemeinen Habitat-Signifikanztest"
    )
  ) +
  ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(panel.grid.minor = ggplot2::element_blank())

ggplot2::ggsave(
  file.path(ausgabeordner, "Abbildung_Habitat_deskriptiv.png"),
  abbildung_habitat,
  width = 18,
  height = 12,
  units = "cm",
  dpi = 300
)


# 12. Vegetationsarten aufbereiten -----------------------------------------

# Arten der Klasse unter_5 werden nicht auf 2,5 % oder einen anderen
# erfundenen Prozentwert gesetzt. Sie werden in Präsenzanalysen als vorhanden
# gewertet. In numerischen Deckungsmodellen bleiben sie NA und werden dort
# ausgeschlossen. Ihre dokumentierte Höhe darf weiterhin verwendet werden.

arten_sauber <- arten |>
  dplyr::mutate(
    deutscher_artname = trimws(as.character(deutscher_artname)),
    wissenschaftlicher_artname = trimws(
      as.character(wissenschaftlicher_artname)
    ),
    art_id = dplyr::if_else(
      !is.na(wissenschaftlicher_artname) &
        wissenschaftlicher_artname != "",
      wissenschaftlicher_artname,
      deutscher_artname
    ),
    art_label = dplyr::if_else(
      !is.na(wissenschaftlicher_artname) &
        wissenschaftlicher_artname != "",
      paste0(deutscher_artname, " (", wissenschaftlicher_artname, ")"),
      deutscher_artname
    )
  ) |>
  dplyr::filter(
    !is.na(deutscher_artname),
    deutscher_artname != "",
    !grepl("^ohne\\b", deutscher_artname, ignore.case = TRUE)
  )

arten_je_strauss <- arten_sauber |>
  dplyr::group_by(
    strauss_id,
    flaeche_id,
    schicht,
    art_id
  ) |>
  dplyr::summarise(
    art_label = dplyr::first(art_label),
    vorhanden = 1L,
    n_eintraege = dplyr::n(),
    unter_5 = any(deckungsklasse == "unter_5"),
    deckung_exakt = {
      werte <- deckung_prozent[
        deckungsklasse == "exakt" & !is.na(deckung_prozent)
      ]

      if (any(deckungsklasse == "unter_5") || length(werte) == 0) {
        NA_real_
      } else {
        sum(werte)
      }
    },
    mittlere_hoehe_m = if (all(is.na(mittlere_hoehe_m))) {
      NA_real_
    } else {
      mean(mittlere_hoehe_m, na.rm = TRUE)
    },
    .groups = "drop"
  )

arten_haeufigkeit <- arten_je_strauss |>
  dplyr::group_by(
    schicht,
    art_id
  ) |>
  dplyr::summarise(
    art_label = dplyr::first(art_label),
    n_straeusse = dplyr::n_distinct(strauss_id),
    n_flaechen = dplyr::n_distinct(flaeche_id),
    flaechen = paste(sort(unique(flaeche_id)), collapse = ", "),
    n_unter_5 = sum(unter_5),
    n_mit_exakter_deckung = sum(!is.na(deckung_exakt)),
    n_mit_hoehe = sum(!is.na(mittlere_hoehe_m)),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(n_straeusse), schicht, art_id)

schreibe_csv(
  arten_haeufigkeit,
  "Tabelle_Arten_Haeufigkeit.csv"
)


# 13. Explorative Modelle zur Präsenz häufiger Arten -----------------------

# Mindestvoraussetzung:
# - Art in mindestens 10 Sträußen vorhanden
# - Art in mindestens 10 Sträußen nicht vorhanden
# - Vorkommen auf mindestens zwei Flächen
# Mehrere Arten werden getestet; deshalb wird zusätzlich eine
# Benjamini-Hochberg-Korrektur ausgegeben.

kandidaten_praesenz <- arten_haeufigkeit |>
  dplyr::filter(
    n_straeusse >= 10,
    n_straeusse <= 50,
    n_flaechen >= 2
  )

ergebnisse_art_praesenz <- list()

if (nrow(kandidaten_praesenz) > 0) {
  for (i in seq_len(nrow(kandidaten_praesenz))) {
    art <- kandidaten_praesenz[i, ]

    vorhandene_straeusse <- arten_je_strauss |>
      dplyr::filter(
        schicht == art$schicht,
        art_id == art$art_id
      ) |>
      dplyr::pull(strauss_id)

    daten_art <- endpunkt45 |>
      dplyr::mutate(
        art_vorhanden = as.integer(strauss_id %in% vorhandene_straeusse)
      )

    variation_je_flaeche <- daten_art |>
      dplyr::distinct(strauss_id, flaeche_id, art_vorhanden) |>
      dplyr::group_by(flaeche_id) |>
      dplyr::summarise(
        n_werte = dplyr::n_distinct(art_vorhanden),
        .groups = "drop"
      )

    if (!any(variation_je_flaeche$n_werte == 2)) next

    formel_art <- stats::as.formula(
      paste(
        "angenommen ~ apfelsorte + flaeche_id + durchmesser_01cm +",
        "art_vorhanden + (1 | strauss_id)"
      )
    )

    modell_art <- fit_glmer_sicher(
      formel_art,
      daten_art,
      paste0("Artpraesenz_", art$art_id)
    )

    if (is.null(modell_art)) next

    term <- extrahiere_term(modell_art, "art_vorhanden")
    test <- lrt_ergebnis(
      modell_grund,
      modell_art,
      paste0("Präsenz: ", art$art_label)
    )

    ergebnisse_art_praesenz[[length(ergebnisse_art_praesenz) + 1]] <-
      data.frame(
        schicht = art$schicht,
        art_id = art$art_id,
        art_label = art$art_label,
        n_straeusse_vorhanden = art$n_straeusse,
        beta = term$beta,
        standardfehler = term$standardfehler,
        odds_ratio = term$odds_ratio,
        ci_unten = term$ci_unten,
        ci_oben = term$ci_oben,
        p_wert_wald = term$p_wert,
        p_wert_lrt = test$p_wert,
        stringsAsFactors = FALSE
      )
  }
}

if (length(ergebnisse_art_praesenz) == 0) {
  ergebnisse_art_praesenz <- data.frame(
    schicht = character(),
    art_id = character(),
    art_label = character(),
    n_straeusse_vorhanden = integer(),
    beta = numeric(),
    standardfehler = numeric(),
    odds_ratio = numeric(),
    ci_unten = numeric(),
    ci_oben = numeric(),
    p_wert_wald = numeric(),
    p_wert_lrt = numeric(),
    p_bh = numeric(),
    stringsAsFactors = FALSE
  )
} else {
  ergebnisse_art_praesenz <- dplyr::bind_rows(ergebnisse_art_praesenz)
}

if (nrow(ergebnisse_art_praesenz) > 0) {
  ergebnisse_art_praesenz$p_bh <- stats::p.adjust(
    ergebnisse_art_praesenz$p_wert_lrt,
    method = "BH"
  )

  ergebnisse_art_praesenz <- ergebnisse_art_praesenz |>
    dplyr::arrange(p_bh, p_wert_lrt)
}

schreibe_csv(
  ergebnisse_art_praesenz,
  "Explorativ_Arten_Praesenz.csv"
)


# 14. Explorative Modelle zur exakten Artdeckung ---------------------------

# Abwesende Arten erhalten 0 %. Arten mit dokumentiertem unter_5 werden nicht
# als 0 behandelt, sondern aus dem jeweiligen numerischen Deckungsmodell
# ausgeschlossen. Ein Modell wird nur gerechnet, wenn mindestens 10 Sträuße
# eine exakte positive Deckung besitzen und insgesamt mindestens 30 Sträuße
# verwendbar bleiben.

kandidaten_deckung <- arten_haeufigkeit |>
  dplyr::filter(
    n_mit_exakter_deckung >= 10,
    n_flaechen >= 2
  )

ergebnisse_art_deckung <- list()

if (nrow(kandidaten_deckung) > 0) {
  for (i in seq_len(nrow(kandidaten_deckung))) {
    art <- kandidaten_deckung[i, ]

    art_lookup <- arten_je_strauss |>
      dplyr::filter(
        schicht == art$schicht,
        art_id == art$art_id
      ) |>
      dplyr::select(
        strauss_id,
        deckung_exakt,
        unter_5
      )

    daten_art <- endpunkt45 |>
      dplyr::left_join(
        art_lookup,
        by = "strauss_id"
      ) |>
      dplyr::mutate(
        art_deckung_5pp = dplyr::case_when(
          is.na(unter_5) ~ 0,
          unter_5 ~ NA_real_,
          !is.na(deckung_exakt) ~ deckung_exakt / 5,
          TRUE ~ NA_real_
        )
      ) |>
      dplyr::filter(!is.na(art_deckung_5pp)) |>
      droplevels()

    n_straeusse_nutzbar <- dplyr::n_distinct(daten_art$strauss_id)
    n_straeusse_positiv <- daten_art |>
      dplyr::filter(art_deckung_5pp > 0) |>
      dplyr::summarise(n = dplyr::n_distinct(strauss_id)) |>
      dplyr::pull(n)

    if (
      n_straeusse_nutzbar < 30 ||
        n_straeusse_positiv < 10 ||
        stats::sd(daten_art$art_deckung_5pp) == 0 ||
        dplyr::n_distinct(daten_art$flaeche_id) < 2
    ) next

    modell_ohne_art <- fit_glmer_sicher(
      formel_grundmodell,
      daten_art,
      paste0("Artdeckung_Grundmodell_", art$art_id)
    )

    formel_art <- stats::as.formula(
      paste(
        "angenommen ~ apfelsorte + flaeche_id + durchmesser_01cm +",
        "art_deckung_5pp + (1 | strauss_id)"
      )
    )

    modell_art <- fit_glmer_sicher(
      formel_art,
      daten_art,
      paste0("Artdeckung_", art$art_id)
    )

    if (is.null(modell_ohne_art) || is.null(modell_art)) next

    term <- extrahiere_term(modell_art, "art_deckung_5pp")
    test <- lrt_ergebnis(
      modell_ohne_art,
      modell_art,
      paste0("Exakte Deckung: ", art$art_label)
    )

    ergebnisse_art_deckung[[length(ergebnisse_art_deckung) + 1]] <-
      data.frame(
        schicht = art$schicht,
        art_id = art$art_id,
        art_label = art$art_label,
        n_straeusse_nutzbar = n_straeusse_nutzbar,
        n_straeusse_exakt_positiv = n_straeusse_positiv,
        n_unter_5_ausgeschlossen = art$n_unter_5,
        effekt_einheit = "pro 5 Prozentpunkte exakte Artdeckung",
        beta = term$beta,
        standardfehler = term$standardfehler,
        odds_ratio = term$odds_ratio,
        ci_unten = term$ci_unten,
        ci_oben = term$ci_oben,
        p_wert_wald = term$p_wert,
        p_wert_lrt = test$p_wert,
        stringsAsFactors = FALSE
      )
  }
}

if (length(ergebnisse_art_deckung) == 0) {
  ergebnisse_art_deckung <- data.frame(
    schicht = character(),
    art_id = character(),
    art_label = character(),
    n_straeusse_nutzbar = integer(),
    n_straeusse_exakt_positiv = integer(),
    n_unter_5_ausgeschlossen = integer(),
    effekt_einheit = character(),
    beta = numeric(),
    standardfehler = numeric(),
    odds_ratio = numeric(),
    ci_unten = numeric(),
    ci_oben = numeric(),
    p_wert_wald = numeric(),
    p_wert_lrt = numeric(),
    p_bh = numeric(),
    stringsAsFactors = FALSE
  )
} else {
  ergebnisse_art_deckung <- dplyr::bind_rows(ergebnisse_art_deckung)
}

if (nrow(ergebnisse_art_deckung) > 0) {
  ergebnisse_art_deckung$p_bh <- stats::p.adjust(
    ergebnisse_art_deckung$p_wert_lrt,
    method = "BH"
  )

  ergebnisse_art_deckung <- ergebnisse_art_deckung |>
    dplyr::arrange(p_bh, p_wert_lrt)
}

schreibe_csv(
  ergebnisse_art_deckung,
  "Explorativ_Arten_Exakte_Deckung.csv"
)


# 15. Explorative Modelle zur Höhe einzelner Arten -------------------------

# Die Höhe wird nur unter den Sträußen verglichen, in denen die jeweilige Art
# vorhanden war. Der Effekt gilt pro einer Standardabweichung mehr Höhe.
# Mindestvoraussetzung: Höhe in mindestens 12 Sträußen, mindestens zwei
# Flächen und mindestens vier unterschiedliche Höhenwerte.

kandidaten_hoehe <- arten_haeufigkeit |>
  dplyr::filter(
    n_mit_hoehe >= 12,
    n_flaechen >= 2
  )

ergebnisse_art_hoehe <- list()

if (nrow(kandidaten_hoehe) > 0) {
  for (i in seq_len(nrow(kandidaten_hoehe))) {
    art <- kandidaten_hoehe[i, ]

    hoehen_lookup <- arten_je_strauss |>
      dplyr::filter(
        schicht == art$schicht,
        art_id == art$art_id,
        !is.na(mittlere_hoehe_m)
      ) |>
      dplyr::select(
        strauss_id,
        art_hoehe_m = mittlere_hoehe_m
      )

    if (dplyr::n_distinct(hoehen_lookup$art_hoehe_m) < 4) next

    hoehen_mittel <- mean(hoehen_lookup$art_hoehe_m)
    hoehen_sd <- stats::sd(hoehen_lookup$art_hoehe_m)

    if (is.na(hoehen_sd) || hoehen_sd <= 0) next

    daten_art <- endpunkt45 |>
      dplyr::inner_join(
        hoehen_lookup,
        by = "strauss_id"
      ) |>
      dplyr::mutate(
        art_hoehe_z = (art_hoehe_m - hoehen_mittel) / hoehen_sd
      ) |>
      droplevels()

    if (
      dplyr::n_distinct(daten_art$strauss_id) < 12 ||
        dplyr::n_distinct(daten_art$flaeche_id) < 2
    ) next

    modell_ohne_art <- fit_glmer_sicher(
      formel_grundmodell,
      daten_art,
      paste0("Arthoehe_Grundmodell_", art$art_id)
    )

    formel_art <- stats::as.formula(
      paste(
        "angenommen ~ apfelsorte + flaeche_id + durchmesser_01cm +",
        "art_hoehe_z + (1 | strauss_id)"
      )
    )

    modell_art <- fit_glmer_sicher(
      formel_art,
      daten_art,
      paste0("Arthoehe_", art$art_id)
    )

    if (is.null(modell_ohne_art) || is.null(modell_art)) next

    term <- extrahiere_term(modell_art, "art_hoehe_z")
    test <- lrt_ergebnis(
      modell_ohne_art,
      modell_art,
      paste0("Höhe: ", art$art_label)
    )

    ergebnisse_art_hoehe[[length(ergebnisse_art_hoehe) + 1]] <-
      data.frame(
        schicht = art$schicht,
        art_id = art$art_id,
        art_label = art$art_label,
        n_straeusse_mit_art_und_hoehe = dplyr::n_distinct(
          daten_art$strauss_id
        ),
        mittlere_hoehe_m = hoehen_mittel,
        standardabweichung_hoehe_m = hoehen_sd,
        effekt_einheit = "pro eine Standardabweichung mehr Höhe",
        beta = term$beta,
        standardfehler = term$standardfehler,
        odds_ratio = term$odds_ratio,
        ci_unten = term$ci_unten,
        ci_oben = term$ci_oben,
        p_wert_wald = term$p_wert,
        p_wert_lrt = test$p_wert,
        stringsAsFactors = FALSE
      )
  }
}

if (length(ergebnisse_art_hoehe) == 0) {
  ergebnisse_art_hoehe <- data.frame(
    schicht = character(),
    art_id = character(),
    art_label = character(),
    n_straeusse_mit_art_und_hoehe = integer(),
    mittlere_hoehe_m = numeric(),
    standardabweichung_hoehe_m = numeric(),
    effekt_einheit = character(),
    beta = numeric(),
    standardfehler = numeric(),
    odds_ratio = numeric(),
    ci_unten = numeric(),
    ci_oben = numeric(),
    p_wert_wald = numeric(),
    p_wert_lrt = numeric(),
    p_bh = numeric(),
    stringsAsFactors = FALSE
  )
} else {
  ergebnisse_art_hoehe <- dplyr::bind_rows(ergebnisse_art_hoehe)
}

if (nrow(ergebnisse_art_hoehe) > 0) {
  ergebnisse_art_hoehe$p_bh <- stats::p.adjust(
    ergebnisse_art_hoehe$p_wert_lrt,
    method = "BH"
  )

  ergebnisse_art_hoehe <- ergebnisse_art_hoehe |>
    dplyr::arrange(p_bh, p_wert_lrt)
}

schreibe_csv(
  ergebnisse_art_hoehe,
  "Explorativ_Arten_Hoehe.csv"
)


# 16. Mittlere Höhe der Vegetationsschichten -------------------------------

# Pro Strauß wird der ungewichtete Mittelwert der dokumentierten Artenhöhen
# innerhalb einer Schicht gebildet. Arten unter 5 % werden hier berücksichtigt,
# weil ihre Höhe bekannt ist. Das ist keine deckungsgewichtete Bestandeshöhe.

schichthoehen <- arten_je_strauss |>
  dplyr::filter(!is.na(mittlere_hoehe_m)) |>
  dplyr::group_by(
    strauss_id,
    flaeche_id,
    schicht
  ) |>
  dplyr::summarise(
    mittlere_artenhoehe_m = mean(mittlere_hoehe_m),
    n_arten_mit_hoehe = dplyr::n(),
    .groups = "drop"
  )

schicht_kandidaten <- schichthoehen |>
  dplyr::group_by(schicht) |>
  dplyr::summarise(
    n_straeusse = dplyr::n_distinct(strauss_id),
    n_flaechen = dplyr::n_distinct(flaeche_id),
    .groups = "drop"
  ) |>
  dplyr::filter(
    n_straeusse >= 15,
    n_flaechen >= 2
  )

ergebnisse_schichthoehe <- list()

if (nrow(schicht_kandidaten) > 0) {
  for (i in seq_len(nrow(schicht_kandidaten))) {
    schicht_aktuell <- schicht_kandidaten$schicht[i]

    lookup <- schichthoehen |>
      dplyr::filter(schicht == schicht_aktuell) |>
      dplyr::select(
        strauss_id,
        schichthoehe_m = mittlere_artenhoehe_m
      )

    hoehe_mittel <- mean(lookup$schichthoehe_m)
    hoehe_sd <- stats::sd(lookup$schichthoehe_m)

    if (is.na(hoehe_sd) || hoehe_sd <= 0) next

    daten_schicht <- endpunkt45 |>
      dplyr::inner_join(lookup, by = "strauss_id") |>
      dplyr::mutate(
        schichthoehe_z = (schichthoehe_m - hoehe_mittel) / hoehe_sd
      ) |>
      droplevels()

    modell_ohne_hoehe <- fit_glmer_sicher(
      formel_grundmodell,
      daten_schicht,
      paste0("Schichthoehe_Grundmodell_", schicht_aktuell)
    )

    formel_hoehe <- stats::as.formula(
      paste(
        "angenommen ~ apfelsorte + flaeche_id + durchmesser_01cm +",
        "schichthoehe_z + (1 | strauss_id)"
      )
    )

    modell_hoehe <- fit_glmer_sicher(
      formel_hoehe,
      daten_schicht,
      paste0("Schichthoehe_", schicht_aktuell)
    )

    if (is.null(modell_ohne_hoehe) || is.null(modell_hoehe)) next

    term <- extrahiere_term(modell_hoehe, "schichthoehe_z")
    test <- lrt_ergebnis(
      modell_ohne_hoehe,
      modell_hoehe,
      paste0("Mittlere Artenhöhe der Schicht: ", schicht_aktuell)
    )

    ergebnisse_schichthoehe[[length(ergebnisse_schichthoehe) + 1]] <-
      data.frame(
        schicht = schicht_aktuell,
        n_straeusse = dplyr::n_distinct(daten_schicht$strauss_id),
        mittlere_hoehe_m = hoehe_mittel,
        standardabweichung_hoehe_m = hoehe_sd,
        effekt_einheit = "pro eine Standardabweichung mehr mittlere Artenhöhe",
        beta = term$beta,
        standardfehler = term$standardfehler,
        odds_ratio = term$odds_ratio,
        ci_unten = term$ci_unten,
        ci_oben = term$ci_oben,
        p_wert_wald = term$p_wert,
        p_wert_lrt = test$p_wert,
        stringsAsFactors = FALSE
      )
  }
}

if (length(ergebnisse_schichthoehe) == 0) {
  ergebnisse_schichthoehe <- data.frame(
    schicht = character(),
    n_straeusse = integer(),
    mittlere_hoehe_m = numeric(),
    standardabweichung_hoehe_m = numeric(),
    effekt_einheit = character(),
    beta = numeric(),
    standardfehler = numeric(),
    odds_ratio = numeric(),
    ci_unten = numeric(),
    ci_oben = numeric(),
    p_wert_wald = numeric(),
    p_wert_lrt = numeric(),
    p_bh = numeric(),
    stringsAsFactors = FALSE
  )
} else {
  ergebnisse_schichthoehe <- dplyr::bind_rows(ergebnisse_schichthoehe)
}

if (nrow(ergebnisse_schichthoehe) > 0) {
  ergebnisse_schichthoehe$p_bh <- stats::p.adjust(
    ergebnisse_schichthoehe$p_wert_lrt,
    method = "BH"
  )

  ergebnisse_schichthoehe <- ergebnisse_schichthoehe |>
    dplyr::arrange(p_bh, p_wert_lrt)
}

schreibe_csv(
  ergebnisse_schichthoehe,
  "Explorativ_Schichthoehen.csv"
)


# 17. Abbildungen für explorative Artenmodelle -----------------------------

erstelle_forestplot <- function(
  daten,
  dateiname,
  titel,
  untertitel,
  x_beschriftung
) {
  if (nrow(daten) == 0) return(invisible(NULL))

  plot_daten <- daten |>
    dplyr::filter(
      is.finite(odds_ratio),
      is.finite(ci_unten),
      is.finite(ci_oben),
      ci_unten > 0,
      ci_oben > 0
    ) |>
    dplyr::mutate(signifikant_bh = p_bh < 0.05)

  if (nrow(plot_daten) == 0) return(invisible(NULL))

  abbildung <- ggplot2::ggplot(
    plot_daten,
    ggplot2::aes(
      x = odds_ratio,
      y = stats::reorder(art_label, odds_ratio),
      color = signifikant_bh
    )
  ) +
    ggplot2::geom_vline(
      xintercept = 1,
      linetype = "dashed",
      color = "grey40"
    ) +
    ggplot2::geom_errorbarh(
      ggplot2::aes(xmin = ci_unten, xmax = ci_oben),
      height = 0.15
    ) +
    ggplot2::geom_point(size = 2.5) +
    ggplot2::scale_x_log10() +
    ggplot2::scale_color_manual(
      values = c(`FALSE` = "#555555", `TRUE` = "#C00000"),
      labels = c(`FALSE` = "nein", `TRUE` = "ja")
    ) +
    ggplot2::labs(
      x = x_beschriftung,
      y = NULL,
      color = "BH-korrigiert\nsignifikant",
      title = titel,
      subtitle = untertitel
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())

  ggplot2::ggsave(
    file.path(ausgabeordner, dateiname),
    abbildung,
    width = 23,
    height = max(12, 1.0 * nrow(plot_daten) + 5),
    units = "cm",
    dpi = 300,
    limitsize = FALSE
  )
}

erstelle_forestplot(
  ergebnisse_art_praesenz,
  "Abbildung_Arten_Praesenz.png",
  "Explorative Zusammenhänge zwischen Artenpräsenz und Annahme",
  "Nur ausreichend häufige Arten; p-Werte mit Benjamini-Hochberg-Korrektur",
  "Odds Ratio: Art vorhanden gegenüber nicht vorhanden"
)

erstelle_forestplot(
  ergebnisse_art_deckung,
  "Abbildung_Arten_Exakte_Deckung.png",
  "Explorative Zusammenhänge zwischen Artdeckung und Annahme",
  "Einträge unter 5 % wurden nicht numerisch ersetzt und hier ausgeschlossen",
  "Odds Ratio je 5 Prozentpunkte exakte Artdeckung"
)

erstelle_forestplot(
  ergebnisse_art_hoehe,
  "Abbildung_Arten_Hoehe.png",
  "Explorative Zusammenhänge zwischen Artenhöhe und Annahme",
  "Höheneffekt nur unter Sträußen mit vorhandener Art; BH-Korrektur",
  "Odds Ratio je eine Standardabweichung mehr Höhe"
)


# 18. Modellzusammenfassungen und Diagnostik -------------------------------

capture.output(
  {
    cat("GRUNDMODELL OHNE VEGETATION\n")
    cat("============================\n\n")
    print(summary(modell_grund))

    cat("\n\nBODENZUSAMMENSETZUNG\n")
    cat("=====================\n\n")
    print(summary(modell_boden))
    cat("\nGlobaler Test:\n")
    print(test_boden_global)
    cat("\nAustauschkontraste:\n")
    print(kontraste_boden)

    cat("\n\nBAUMSCHICHT\n")
    cat("===========\n\n")
    if (!is.null(modell_baumschicht)) print(summary(modell_baumschicht))
    cat("\nTest der Baumschicht:\n")
    print(test_baumschicht)
  },
  file = file.path(
    ausgabeordner,
    "Modell_Vegetation_Ausgabe.txt"
  )
)

diagnostik_tabelle <- dplyr::bind_rows(modell_diagnostik)

schreibe_csv(
  diagnostik_tabelle,
  "Modell_Diagnostik.csv"
)


# 19. Automatische verständliche Ergebniszusammenfassung ------------------

zusammenfassung <- c(
  "VEGETATION, FELDRAND UND ANNAHME BIS TAG 45",
  "============================================",
  "",
  paste0(
    "Analysiert wurden 300 Reiser in 60 Sträußen. Alle ",
    anzahl_imputiert,
    " imputierten Analyse-Durchmesser wurden wie vereinbart verwendet."
  ),
  "",
  "1. Bodenzusammensetzung als Ganzes",
  paste0(
    "Globaler Likelihood-Ratio-Test: p = ",
    formatiere_p(test_boden_global$p_wert[1]),
    "."
  )
)

if (!is.na(test_boden_global$p_wert[1])) {
  if (test_boden_global$p_wert[1] < 0.05) {
    zusammenfassung <- c(
      zusammenfassung,
      paste(
        "Die Zusammensetzung aus Gras, Kräutern/Sträuchern, Totholz und",
        "keinem Bewuchs steht insgesamt statistisch signifikant mit der",
        "Annahme in Zusammenhang."
      )
    )
  } else {
    zusammenfassung <- c(
      zusammenfassung,
      paste(
        "Mit diesen Daten wurde kein statistisch signifikanter globaler",
        "Zusammenhang der Bodenzusammensetzung mit der Annahme nachgewiesen."
      )
    )
  }
}

gras_vs_kraeuter <- kontraste_boden |>
  dplyr::filter(
    komponente_hinzu == "Gras",
    komponente_ersetzt == "Kraeuter_und_Straeucher"
  )

zusammenfassung <- c(
  zusammenfassung,
  "",
  "2. Gerichtete Hypothese: mehr Gras anstelle von Kräutern/Sträuchern"
)

if (nrow(gras_vs_kraeuter) == 1) {
  zusammenfassung <- c(
    zusammenfassung,
    paste0(
      "Odds Ratio je Austausch von 5 Prozentpunkten = ",
      formatiere_zahl(gras_vs_kraeuter$odds_ratio),
      "; 95-%-KI ",
      formatiere_zahl(gras_vs_kraeuter$ci_unten),
      " bis ",
      formatiere_zahl(gras_vs_kraeuter$ci_oben),
      "; unbereinigtes p = ",
      formatiere_p(gras_vs_kraeuter$p_wert),
      "; BH-korrigiertes p = ",
      formatiere_p(gras_vs_kraeuter$p_bh),
      "."
    )
  )

  if (
    !is.na(gras_vs_kraeuter$p_bh) &&
      gras_vs_kraeuter$p_bh < 0.05 &&
      gras_vs_kraeuter$odds_ratio > 1
  ) {
    zusammenfassung <- c(
      zusammenfassung,
      "Die gerichtete Hypothese wird durch diesen Vergleich unterstützt."
    )
  } else if (
    !is.na(gras_vs_kraeuter$p_bh) &&
      gras_vs_kraeuter$p_bh < 0.05 &&
      gras_vs_kraeuter$odds_ratio < 1
  ) {
    zusammenfassung <- c(
      zusammenfassung,
      "Es besteht ein signifikanter Zusammenhang, aber entgegen der erwarteten Richtung."
    )
  } else {
    zusammenfassung <- c(
      zusammenfassung,
      "Die gerichtete Hypothese wird durch diesen Vergleich nicht statistisch bestätigt."
    )
  }
}

zusammenfassung <- c(
  zusammenfassung,
  "",
  "3. Baumschicht",
  paste0(
    "Odds Ratio je 5 Prozentpunkte = ",
    formatiere_zahl(ergebnis_baumschicht$odds_ratio[1]),
    "; p = ",
    formatiere_p(ergebnis_baumschicht$p_global_lrt[1]),
    "."
  ),
  "",
  "4. Feldrand gegenüber Waldfläche",
  paste(
    "Dieser Vergleich wird nur deskriptiv dargestellt. F1 und F2 sind",
    "Wald-Feld-Grenzen, F3 ist die einzige Waldfläche. Mit nur zwei gegen",
    "eine Fläche wäre ein Reiser-basierter Signifikanztest Pseudoreplikation",
    "und könnte den Habitattyp nicht vom Effekt der konkreten Fläche trennen."
  )
)

for (i in seq_len(nrow(flaechen_deskriptiv))) {
  zusammenfassung <- c(
    zusammenfassung,
    paste0(
      as.character(flaechen_deskriptiv$flaeche_id[i]),
      " (",
      as.character(flaechen_deskriptiv$habitat[i]),
      "): ",
      flaechen_deskriptiv$n_angenommen[i],
      " von ",
      flaechen_deskriptiv$n_reiser[i],
      " Reisern = ",
      formatiere_zahl(100 * flaechen_deskriptiv$annahmerate[i], 1),
      " %."
    )
  )
}

zusammenfassung <- c(
  zusammenfassung,
  "",
  "5. Arten und Höhen (explorativ)",
  paste0(
    nrow(ergebnisse_art_praesenz),
    " ausreichend häufige Arten wurden auf Präsenz geprüft; ",
    if (nrow(ergebnisse_art_praesenz) == 0) {
      0
    } else {
      sum(ergebnisse_art_praesenz$p_bh < 0.05, na.rm = TRUE)
    },
    " blieben nach BH-Korrektur signifikant."
  ),
  paste0(
    nrow(ergebnisse_art_deckung),
    " Arten wurden auf exakte Deckung geprüft; ",
    if (nrow(ergebnisse_art_deckung) == 0) {
      0
    } else {
      sum(ergebnisse_art_deckung$p_bh < 0.05, na.rm = TRUE)
    },
    " blieben nach BH-Korrektur signifikant."
  ),
  paste0(
    nrow(ergebnisse_art_hoehe),
    " Arten wurden auf Höhe geprüft; ",
    if (nrow(ergebnisse_art_hoehe) == 0) {
      0
    } else {
      sum(ergebnisse_art_hoehe$p_bh < 0.05, na.rm = TRUE)
    },
    " blieben nach BH-Korrektur signifikant."
  ),
  paste(
    "Arten der Klasse unter_5 wurden in Präsenzanalysen als vorhanden",
    "berücksichtigt. Für sie wurde kein künstlicher Prozentwert angenommen."
  ),
  "",
  "6. Unbedingt bei der Interpretation beachten",
  paste(
    "Die dokumentierte Vegetation wird für alle drei Flächen als repräsentativ",
    "für die Bedingungen während des Versuchs behandelt. Auf F2 orientierte",
    "sich die Aufnahme gezielt an der verbliebenen, nicht gemähten Vegetation."
  ),
  paste(
    "Da die Vegetation nicht vor Versuchsbeginn experimentell festgelegt",
    "wurde, sind die Ergebnisse dennoch als Zusammenhänge und nicht als",
    "sicherer kausaler Einfluss der Vegetation zu formulieren."
  ),
  paste(
    "Totholz und kein Bewuchs waren jeweils nur in wenigen Sträußen größer",
    "als 0 %. Deren Effekte können deshalb sehr ungenau sein und müssen anhand",
    "der Konfidenzintervalle und Modelldiagnostik beurteilt werden."
  ),
  paste(
    "Ein p-Wert über 0,05 beweist nicht, dass kein Zusammenhang existiert;",
    "er bedeutet nur, dass mit diesen Daten kein hinreichend eindeutiger",
    "statistischer Nachweis erbracht wurde."
  )
)

writeLines(
  zusammenfassung,
  file.path(
    ausgabeordner,
    "00_Zusammenfassung_Vegetationsanalyse.txt"
  ),
  useBytes = TRUE
)


# 20. Reproduzierbarkeit ---------------------------------------------------

capture.output(
  sessionInfo(),
  file = file.path(ausgabeordner, "R_SessionInfo_Vegetation.txt")
)

message("")
message("Vegetationsanalyse abgeschlossen.")
message("Ergebnisse liegen in: ", ausgabeordner)
message(
  "Beginne mit der Datei 00_Zusammenfassung_Vegetationsanalyse.txt."
)
