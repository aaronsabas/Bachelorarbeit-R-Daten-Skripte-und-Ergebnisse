# =============================================================================
# Bachelorarbeit Aaron Sabas
# Sensitivitaetsanalyse: Flaeche fest oder zufaellig
# Zielvariable: Annahme bis Tag 45; stabile Vegetations-Hauptanalysen
# =============================================================================
#
# Verglichen werden:
# 1. Grundmodell ohne Vegetation,
# 2. Zusammensetzung der Bodenschicht (Kraeuter/Straeucher als Referenz),
# 3. Baumschicht separat.
# 4. Alle sechs Austauschvergleiche der Bodenschicht in derselben Richtung
#    wie in der Vegetations-Hauptanalyse, jeweils fuer beide Flaechenvarianten.
#    BH-Anpassung getrennt innerhalb der sechs Vergleiche je Variante.
#
# Die explorativen Einzelart- und Artenhoehenmodelle werden hier absichtlich
# nicht erneut gerechnet: Dort gab es bereits singulaere/instabile Modelle,
# und Holger empfahl fuer diese duenne Datenbasis eher deskriptive Ergebnisse.
#
# START: Skript oeffnen, "Source" anklicken und die R-Masterdatei waehlen.
# =============================================================================


# 1. Pakete -----------------------------------------------------------------

pakete <- c("readxl", "dplyr", "lme4")
fehlende <- pakete[!vapply(pakete, requireNamespace, logical(1), quietly = TRUE)]
if (length(fehlende) > 0) {
  install.packages(fehlende, repos = "https://cloud.r-project.org")
}

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(lme4)
})


# 2. Daten einlesen ----------------------------------------------------------

datei <- file.choose()
ausgabeordner <- file.path(
  dirname(datei),
  "R_Ergebnisse_Vergleich_Flaechenstruktur_Vegetation"
)
dir.create(ausgabeordner, showWarnings = FALSE, recursive = TRUE)

frass <- read_excel(datei, sheet = "05_Frass_long", col_types = "text")
reiser <- read_excel(datei, sheet = "04_Reiser", col_types = "text")
vegetation <- read_excel(datei, sheet = "06_Vegetation", col_types = "text")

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

vegetation <- vegetation |>
  transmute(
    strauss_id,
    veg_flaeche_id = flaeche_id,
    deckung_baumschicht_prozent = as.numeric(deckung_baumschicht_prozent),
    deckung_gras_prozent = as.numeric(deckung_gras_prozent),
    deckung_kraeuter_straeucher_prozent =
      as.numeric(deckung_kraeuter_straeucher_prozent),
    totholz_prozent = as.numeric(totholz_prozent),
    kein_bewuchs_prozent = as.numeric(kein_bewuchs_prozent),
    bodenschicht_summe_prozent = as.numeric(bodenschicht_summe_prozent)
  )

endpunkt45 <- frass |>
  filter(tage_seit_ausbringung == 45) |>
  select(reiser_id, strauss_id, flaeche_id, apfelsorte, frassstufe_reiser) |>
  left_join(reiser, by = "reiser_id") |>
  left_join(vegetation, by = "strauss_id") |>
  mutate(
    angenommen = as.integer(frassstufe_reiser > 0),
    durchmesser_01cm = durchmesser_cm_analyse / 0.1,
    deckung_gras_5pp = deckung_gras_prozent / 5,
    totholz_5pp = totholz_prozent / 5,
    kein_bewuchs_5pp = kein_bewuchs_prozent / 5,
    baumschicht_5pp = deckung_baumschicht_prozent / 5,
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
if (any(
  is.na(endpunkt45$veg_flaeche_id) |
    as.character(endpunkt45$flaeche_id) != endpunkt45$veg_flaeche_id
)) {
  stop("Flaechenzuordnung von Frass- und Vegetationstabelle stimmt nicht ueberein.")
}
if (any(is.na(endpunkt45$durchmesser_01cm))) {
  stop("Nicht fuer alle Reiser liegt ein Analyse-Durchmesser vor.")
}

deckungsvariablen <- c(
  "deckung_gras_prozent", "deckung_kraeuter_straeucher_prozent",
  "totholz_prozent", "kein_bewuchs_prozent"
)
if (any(is.na(endpunkt45[, deckungsvariablen]))) {
  stop("Mindestens ein Deckungswert der Bodenschicht fehlt.")
}
bodensumme <- rowSums(as.data.frame(endpunkt45[, deckungsvariablen]))
if (any(abs(bodensumme - 100) > 0.001) ||
    any(abs(endpunkt45$bodenschicht_summe_prozent - 100) > 0.001)) {
  stop("Die vier Oberkategorien der Bodenschicht ergeben nicht ueberall 100 %.")
}

write.csv2(
  data.frame(
    kennzahl = c(
      "Reiser", "eindeutige Strauss-IDs",
      "Strauss-IDs mit genau einer Flaeche",
      "Bodensummen gleich 100 Prozent"
    ),
    wert = c(
      nrow(endpunkt45), n_distinct(endpunkt45$strauss_id),
      sum(strauss_zu_flaeche$n_flaechen == 1),
      sum(abs(bodensumme - 100) <= 0.001)
    )
  ),
  file.path(ausgabeordner, "00_Pruefung_IDs_und_Daten.csv"),
  row.names = FALSE
)


# 4. Hilfsfunktionen --------------------------------------------------------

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

term_ergebnis <- function(modell, term) {
  leer <- data.frame(
    term = term, beta = NA_real_, standardfehler = NA_real_,
    z_wert = NA_real_, odds_ratio = NA_real_, ci_unten = NA_real_,
    ci_oben = NA_real_, p_wert = NA_real_
  )
  if (is.null(modell)) {
    return(leer)
  }
  x <- coef(summary(modell))
  if (!term %in% rownames(x)) {
    return(leer)
  }
  b <- x[term, "Estimate"]
  se <- x[term, "Std. Error"]
  data.frame(
    term,
    beta = b,
    standardfehler = se,
    z_wert = x[term, "z value"],
    odds_ratio = exp(b),
    ci_unten = exp(b - 1.96 * se),
    ci_oben = exp(b + 1.96 * se),
    p_wert = x[term, "Pr(>|z|)"]
  )
}

komponenten_kontraste <- function(modell) {
  # Reihenfolge und Richtung stimmen mit komponenten_kontraste() aus der
  # Vegetations-Hauptanalyse ueberein. Ein Paar wird nur einmal ausgewertet.
  komponenten <- c(
    "Gras", "Kraeuter_und_Straeucher", "Totholz", "Kein_Bewuchs"
  )
  term_zu_komponente <- c(
    Gras = "deckung_gras_5pp",
    Kraeuter_und_Straeucher = NA_character_,
    Totholz = "totholz_5pp",
    Kein_Bewuchs = "kein_bewuchs_5pp"
  )
  paare <- utils::combn(komponenten, 2, simplify = FALSE)

  beta <- if (is.null(modell)) NULL else tryCatch(
    lme4::fixef(modell), error = function(e) NULL
  )
  kovarianz <- if (is.null(modell)) NULL else tryCatch(
    as.matrix(stats::vcov(modell)), error = function(e) NULL
  )

  ergebnisse <- lapply(paare, function(paar) {
    hinzu <- paar[1]
    ersetzt <- paar[2]
    term_hinzu <- term_zu_komponente[[hinzu]]
    term_ersetzt <- term_zu_komponente[[ersetzt]]
    # Nur die Exportbeschriftung erhaelt eine fuehrende Null. Texte, die mit
    # einem Minuszeichen beginnen, werden von Excel beim CSV-Oeffnen sonst
    # als Formeln interpretiert. Die Kontrastberechnung nutzt die Rohterme.
    term <- if (is.na(term_hinzu)) {
      paste("0 -", term_ersetzt)
    } else if (is.na(term_ersetzt)) {
      term_hinzu
    } else {
      paste(term_hinzu, "-", term_ersetzt)
    }

    schaetzer <- standardfehler <- z_wert <- p_wert <- NA_real_
    status <- "Modell oder Koeffizientenkovarianz nicht verfuegbar"
    if (!is.null(beta) && !is.null(kovarianz)) {
      relevante_terme <- c(term_hinzu, term_ersetzt)
      relevante_terme <- relevante_terme[!is.na(relevante_terme)]
      if (all(relevante_terme %in% names(beta)) &&
          all(names(beta) %in% rownames(kovarianz)) &&
          all(names(beta) %in% colnames(kovarianz))) {
        kontrast <- setNames(rep(0, length(beta)), names(beta))
        if (!is.na(term_hinzu)) kontrast[term_hinzu] <- 1
        if (!is.na(term_ersetzt)) kontrast[term_ersetzt] <- -1

        # L' V L enthaelt auch die Kovarianz zwischen den Koeffizienten.
        # Die Standardfehler zweier Koeffizienten duerfen nicht einfach
        # voneinander abgezogen werden.
        relevante_namen <- names(kontrast)[kontrast != 0]
        l <- kontrast[relevante_namen]
        v <- kovarianz[relevante_namen, relevante_namen, drop = FALSE]
        b <- beta[relevante_namen]
        if (all(is.finite(b)) && all(is.finite(v))) {
          varianz <- as.numeric(t(l) %*% v %*% l)
          if (is.finite(varianz) && varianz > 0) {
            schaetzer <- sum(l * b)
            standardfehler <- sqrt(varianz)
            z_wert <- schaetzer / standardfehler
            p_wert <- 2 * stats::pnorm(abs(z_wert), lower.tail = FALSE)
            status <- "berechnet"
          } else {
            status <- "Kontrastvarianz nicht positiv oder nicht endlich"
          }
        } else {
          status <- "Koeffizienten oder Kovarianz nicht endlich"
        }
      } else {
        status <- "Benoetigter Koeffizient fehlt"
      }
    }

    data.frame(
      komponente_hinzu = hinzu,
      komponente_ersetzt = ersetzt,
      interpretation = paste0(
        "5 Prozentpunkte ", ersetzt, " werden durch ", hinzu, " ersetzt"
      ),
      term = term,
      beta = schaetzer,
      standardfehler = standardfehler,
      z_wert = z_wert,
      p_wert = p_wert,
      odds_ratio = exp(schaetzer),
      ci_unten = exp(schaetzer - 1.96 * standardfehler),
      ci_oben = exp(schaetzer + 1.96 * standardfehler),
      status = status,
      stringsAsFactors = FALSE
    )
  })

  ergebnisse <- dplyr::bind_rows(ergebnisse)
  # Diese Funktion wird fuer jede Flaechenvariante getrennt aufgerufen.
  # Die Testfamilie besteht jeweils aus genau sechs Austauschvergleichen.
  ergebnisse$p_bh <- stats::p.adjust(
    ergebnisse$p_wert, method = "BH", n = length(paare)
  )
  ergebnisse$richtung <- dplyr::case_when(
    is.na(ergebnisse$odds_ratio) ~ "nicht berechenbar",
    ergebnisse$odds_ratio > 1 ~ "höhere Annahmechance",
    ergebnisse$odds_ratio < 1 ~ "niedrigere Annahmechance",
    TRUE ~ "keine Richtungsänderung"
  )
  ergebnisse
}

diagnostik_modell <- function(fit, modellname, struktur) {
  m <- fit$modell
  if (is.null(m)) {
    return(data.frame(
      modell = modellname, flaechenstruktur = struktur,
      erfolgreich = FALSE, singulaer = NA,
      sd_flaeche = NA_real_, sd_strauss = NA_real_,
      konvergenzmeldung = fit$fehler,
      warnungen = paste(fit$warnungen, collapse = " | ")
    ))
  }
  vc <- as.data.frame(VarCorr(m))
  sd_f <- vc |>
    filter(grp == "flaeche_id", is.na(var2)) |>
    pull(sdcor) |>
    dplyr::first(default = NA_real_)
  sd_s <- vc |>
    filter(grepl("strauss_id", grp), is.na(var2)) |>
    pull(sdcor) |>
    dplyr::first(default = NA_real_)
  meldung <- m@optinfo$conv$lme4$messages
  data.frame(
    modell = modellname, flaechenstruktur = struktur,
    erfolgreich = TRUE, singulaer = isSingular(m, tol = 1e-4),
    sd_flaeche = sd_f, sd_strauss = sd_s,
    konvergenzmeldung = if (is.null(meldung)) "keine" else
      paste(meldung, collapse = " | "),
    warnungen = if (length(fit$warnungen) == 0) "keine" else
      paste(fit$warnungen, collapse = " | ")
  )
}


# 5. Modelle beider Flaechenstrukturen -------------------------------------

formeln <- list(
  Fest = list(
    grund = angenommen ~
      apfelsorte + flaeche_id + durchmesser_01cm + (1 | strauss_id),
    boden = angenommen ~
      apfelsorte + flaeche_id + durchmesser_01cm +
      deckung_gras_5pp + totholz_5pp + kein_bewuchs_5pp +
      (1 | strauss_id),
    baum = angenommen ~
      apfelsorte + flaeche_id + durchmesser_01cm +
      baumschicht_5pp + (1 | strauss_id)
  ),
  Zufaellig_verschachtelt = list(
    grund = angenommen ~
      apfelsorte + durchmesser_01cm + (1 | flaeche_id / strauss_id),
    boden = angenommen ~
      apfelsorte + durchmesser_01cm +
      deckung_gras_5pp + totholz_5pp + kein_bewuchs_5pp +
      (1 | flaeche_id / strauss_id),
    baum = angenommen ~
      apfelsorte + durchmesser_01cm +
      baumschicht_5pp + (1 | flaeche_id / strauss_id)
  )
)

hauptaussagen <- list()
diagnostik <- list()
komponenten <- list()
austauschvergleiche <- list()
modelle <- list()

for (struktur in names(formeln)) {
  fits <- lapply(formeln[[struktur]], fit_glmer_sicher, daten = endpunkt45)
  modelle[[struktur]] <- fits

  for (modellname in names(fits)) {
    diagnostik[[length(diagnostik) + 1]] <- diagnostik_modell(
      fits[[modellname]], modellname, struktur
    )
  }

  if (!is.null(fits$grund$modell) && !is.null(fits$boden$modell)) {
    test_boden <- anova(fits$grund$modell, fits$boden$modell, test = "Chisq")
    hauptaussagen[[length(hauptaussagen) + 1]] <- data.frame(
      analyse = "Bodenzusammensetzung global",
      flaechenstruktur = struktur,
      n_reiser = nrow(endpunkt45),
      AIC_grundmodell = AIC(fits$grund$modell),
      AIC_erweitertes_modell = AIC(fits$boden$modell),
      p_wert_global = p_lrt(test_boden)
    )

  }

  # Alle sechs Kontraste, einschliesslich der drei Vergleiche ohne die
  # Referenzkomponente. Bei einem Modellfehler bleiben sechs markierte
  # Zeilen mit NA erhalten, statt unbemerkt aus der Ausgabe zu verschwinden.
  boden_kontraste <- komponenten_kontraste(fits$boden$modell) |>
    mutate(
      analyse = paste0(
        "5 Prozentpunkte ", komponente_hinzu, " statt ", komponente_ersetzt
      ),
      flaechenstruktur = struktur
    )
  austauschvergleiche[[length(austauschvergleiche) + 1]] <- boden_kontraste
  komponenten[[length(komponenten) + 1]] <- boden_kontraste

  if (!is.null(fits$grund$modell) && !is.null(fits$baum$modell)) {
    test_baum <- anova(fits$grund$modell, fits$baum$modell, test = "Chisq")
    hauptaussagen[[length(hauptaussagen) + 1]] <- data.frame(
      analyse = "Baumschicht separat",
      flaechenstruktur = struktur,
      n_reiser = nrow(endpunkt45),
      AIC_grundmodell = AIC(fits$grund$modell),
      AIC_erweitertes_modell = AIC(fits$baum$modell),
      p_wert_global = p_lrt(test_baum)
    )

    baum <- term_ergebnis(fits$baum$modell, "baumschicht_5pp") |>
      mutate(
        analyse = "5 Prozentpunkte mehr Baumschicht",
        flaechenstruktur = struktur,
        interpretation = "5 Prozentpunkte zusaetzliche Baumschichtdeckung",
        status = ifelse(is.na(odds_ratio), "nicht berechenbar", "berechnet")
      )
    komponenten[[length(komponenten) + 1]] <- baum
  }
}

hauptaussagen <- bind_rows(hauptaussagen)
diagnostik <- bind_rows(diagnostik)
komponenten <- bind_rows(komponenten) |>
  select(analyse, flaechenstruktur, term, odds_ratio,
         ci_unten, ci_oben, p_wert, beta, standardfehler, z_wert,
         p_bh, komponente_hinzu, komponente_ersetzt, interpretation,
         richtung, status)
austauschvergleiche <- bind_rows(austauschvergleiche) |>
  select(komponente_hinzu, komponente_ersetzt, interpretation,
         beta, standardfehler, z_wert, p_wert, odds_ratio,
         ci_unten, ci_oben, p_bh, richtung,
         flaechenstruktur, term, status)


# 6. Ergebnisse speichern ---------------------------------------------------

write.csv2(hauptaussagen,
           file.path(ausgabeordner, "01_Vergleich_Hauptaussagen.csv"),
           row.names = FALSE)
write.csv2(diagnostik,
           file.path(ausgabeordner, "02_Modell_Diagnostik.csv"),
           row.names = FALSE)
write.csv2(komponenten,
           file.path(ausgabeordner, "03_Effekte_je_5_Prozentpunkte.csv"),
           row.names = FALSE)
write.csv2(austauschvergleiche,
           file.path(ausgabeordner, "05_Bodenschicht_Austausch_5pp.csv"),
           row.names = FALSE)

capture.output(
  {
    cat("VERGLEICH DER FLAECHENSTRUKTUR: VEGETATION\n")
    cat("==========================================\n\n")
    print(hauptaussagen)
    cat("\nEFFEKTE JE 5 PROZENTPUNKTE\n")
    print(komponenten)
    cat("\nALLE SECHS AUSTAUSCHVERGLEICHE JE FLAECHENVARIANTE\n")
    print(austauschvergleiche)
    cat("\nMODELLDIAGNOSTIK\n")
    print(diagnostik)
    for (struktur in names(modelle)) {
      for (modellname in names(modelle[[struktur]])) {
        cat("\n\n", toupper(modellname), " - ", struktur, "\n", sep = "")
        if (!is.null(modelle[[struktur]][[modellname]]$modell)) {
          print(summary(modelle[[struktur]][[modellname]]$modell))
        }
      }
    }
  },
  file = file.path(ausgabeordner, "04_Vollstaendige_Modellausgaben.txt")
)

writeLines(
  c(
    "VERGLEICH FESTE GEGEN ZUFAELLIGE FLAECHE: VEGETATION",
    "=====================================================",
    "",
    "Die vier Bodenkategorien ergeben 100 Prozent.",
    "Kraeuter/Straeucher ist deshalb die ausgelassene Referenzkomponente.",
    "Der Graseffekt bedeutet: 5 Prozentpunkte mehr Gras und gleichzeitig",
    "5 Prozentpunkte weniger Kraeuter/Straeucher, Totholz und kein Bewuchs",
    "bleiben dabei konstant. Die Baumschicht wird separat modelliert.",
    "",
    "VOLLSTAENDIGE AUSTAUSCHVERGLEICHE DER BODENSCHICHT",
    "05_Bodenschicht_Austausch_5pp.csv enthaelt sechs Vergleiche je",
    "Flaechenvariante, also insgesamt zwoelf Zeilen. Reihenfolge und",
    "Austauschrichtung entsprechen der Vegetations-Hauptanalyse:",
    "  Gras statt Kraeuter_und_Straeucher",
    "  Gras statt Totholz",
    "  Gras statt Kein_Bewuchs",
    "  Kraeuter_und_Straeucher statt Totholz",
    "  Kraeuter_und_Straeucher statt Kein_Bewuchs",
    "  Totholz statt Kein_Bewuchs",
    "Die uebrigen beiden Bodenschichtanteile bleiben jeweils konstant.",
    "",
    "p_wert bezeichnet den unangepassten zweiseitigen Wald-z-p-Wert.",
    "p_bh ist nach Benjamini und Hochberg angepasst, getrennt innerhalb",
    "der sechs Austauschvergleiche jeder Flaechenvariante.",
    "Die 95%-Konfidenzintervalle sind wie in der Hauptanalyse einzelne",
    "Wald-Intervalle ohne Anpassung fuer multiples Testen.",
    "Eine Umkehrung der Austauschrichtung ergibt das reziproke Odds Ratio",
    "und denselben unangepassten zweiseitigen p-Wert.",
    "Die Spalte term ist eine Textbeschriftung und keine Excel-Formel.",
    "Inverse Referenzkontraste werden deshalb als '0 - totholz_5pp' bzw.",
    "'0 - kein_bewuchs_5pp' ausgegeben. Die fuehrende Null verhindert",
    "#NAME?-Anzeigen beim direkten Oeffnen in Excel. Die Berechnungen",
    "der Odds Ratios, Konfidenzintervalle und p-Werte bleiben unveraendert.",
    "",
    "03_Effekte_je_5_Prozentpunkte.csv enthaelt ebenfalls alle sechs",
    "Austausche je Variante und zusaetzlich den separaten Baumschichteffekt.",
    "Bei erfolgreicher Berechnung aller Modelle sind dies 14 Zeilen.",
    "Fuer den separaten Baumschichteffekt bleibt p_bh absichtlich NA.",
    "Er gehoert nicht zur Testfamilie der sechs Bodenschichtvergleiche.",
    "Die Baumschichtzeilen werden im Gesamtmodellvergleich nur ausgegeben,",
    "wenn Grund- und Baumschichtmodell geschaetzt werden konnten.",
    "",
    "Die globalen Likelihood-Ratio-Tests vergleichen innerhalb jeder",
    "Flaechenvariante das Grundmodell mit dem erweiterten Modell.",
    "Die feste und die zufaellige Flaechenvariante werden anhand ihrer",
    "Ergebnisse gegenuebergestellt, nicht direkt per Likelihood-Ratio-Test.",
    "",
    "Modellstruktur, Eingabedaten und Ausgabeordner wurden beibehalten.",
    "Vorhandene gleichnamige Ergebnisdateien werden beim erneuten Lauf",
    "ueberschrieben. Der Ergebnisordner der Vegetations-Hauptanalyse",
    "wird durch dieses Skript nicht veraendert.",
    "",
    "status = berechnet bedeutet nur, dass der Kontrast numerisch berechnet",
    "werden konnte. Fuer die Belastbarkeit sind zusaetzlich die Warnungen",
    "und die Modell-Diagnostik in 02_Modell_Diagnostik.csv zu beachten.",
    "",
    "Eintraege einzelner Arten unter 5 Prozent werden in dieser Analyse nicht",
    "numerisch eingesetzt. Dieses Skript untersucht die bereits dokumentierten",
    "Oberkategorien der Vegetation. Die Einzelart- und Hoehenmodelle werden wegen",
    "der duennen Datenbasis und frueherer Singularitaet nicht erneut inferenziell",
    "modelliert.",
    "",
    "Bei nur drei Flaechen kann die Flaechenvarianz instabil oder nahe null sein.",
    "Die Strauss-IDs wurden als flaechenuebergreifend eindeutig geprueft."
  ),
  file.path(ausgabeordner, "00_Lesehinweis.txt")
)

capture.output(sessionInfo(), file = file.path(ausgabeordner, "R_SessionInfo.txt"))
message("Analyse abgeschlossen.")
message("Ergebnisse liegen in: ", ausgabeordner)
