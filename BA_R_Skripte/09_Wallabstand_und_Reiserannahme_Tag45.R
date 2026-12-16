# Bachelorarbeit Aaron Sabas. Ergänzungsanalyse vom 02.10.2026.
# Werden Reiser näher am Wall häufiger angenommen?
#
# Bedienung
# Diese Datei in RStudio öffnen und einmal auf Source klicken.
# Im Auswahlfenster die aktuelle Excel-R-Masterdatei auswählen.
# Der Ergebnisordner R_Ergebnisse_Wallabstand_Tag45
# wird neben der Masterdatei angelegt. Frühere Ergebnisordner bleiben erhalten.
# Beginne dort mit 00_Zusammenfassung.txt.
# 98_Abgeschlossen.txt wird nur nach vollständigem Durchlauf geschrieben.
# Bei einem Abbruch steht die Ursache in 00_ABBRUCH.txt.
# Fehlende R-Pakete werden einmalig von CRAN installiert.
# Das Skript verändert die Exceldatei nicht.
#
# Der gemeinsame Endpunkt ist Tag 45. Spätere Termine von F1/F3 werden hier
# nicht mit dem früheren Ende von F2 vermischt.
# Das Vegetationsskript enthält bereits in Abschnitt 16 Schichthöhenmodelle.
#
# Dokumentation der verwendeten Methoden
# https://lme4.github.io/lme4/reference/glmer.html
# https://lme4.github.io/lme4/reference/convergence.html
# https://lme4.github.io/lme4/reference/isSingular.html
# https://rvlenth.github.io/emmeans/articles/comparisons.html
# https://stat.ethz.ch/R-manual/R-devel/library/base/html/sample.html
#
local({

  # Hilfsfunktionen. Jedes Skript ist einzeln ausführbar.
  # Alle eingelesenen Zellen werden zunächst als Text gelesen. Dadurch werden
  # die früheren readxl-Warnungen zu korrektur_hinweis vermieden.

  pakete <- c("readxl", "dplyr", "ggplot2", "systemfonts", "lme4", "emmeans")
  fehlt <- pakete[!vapply(pakete, requireNamespace, logical(1), quietly = TRUE)]
  if (length(fehlt)) {
    utils::install.packages(fehlt, repos = "https://cloud.r-project.org")
  }
  fehlt <- pakete[!vapply(pakete, requireNamespace, logical(1), quietly = TRUE)]
  if (length(fehlt)) stop("Pakete fehlen. ", paste(fehlt, collapse = ", "))

  sortenfolge <- c("Cox Orange", "Kasseler Renette", "Holsteiner Cox",
                   "Edelborsdorfer", "Elstar")
  sortenfarben <- c("Cox Orange" = "#156082", "Kasseler Renette" = "#E97132",
                    "Holsteiner Cox" = "#196B24", "Edelborsdorfer" = "#0F9ED5",
                    "Elstar" = "#A02B93")
  stufenfarben <- c("0" = "#3A7D22", "1" = "#8ED973",
                    "2" = "#F2AA84", "3" = "#C04F15")
  flaechenfarben <- c("F1" = "#156082", "F2" = "#E97132", "F3" = "#196B24")
  flaechenbeschriftung <- ggplot2::as_labeller(
    c(F1 = "Fläche 1", F2 = "Fläche 2", F3 = "Fläche 3")
  )
  schriften <- unique(systemfonts::system_fonts()$family)
  kandidaten <- c("Aptos Narrow", "Aptos", "Arial", "Liberation Sans", "DejaVu Sans")
  schrift <- kandidaten[kandidaten %in% schriften][1]
  if (is.na(schrift)) schrift <- "sans"

  thema <- function() {
    ggplot2::theme_minimal(base_size = 10, base_family = schrift) +
      ggplot2::theme(
        text = ggplot2::element_text(colour = "black"),
        axis.text = ggplot2::element_text(colour = "black", size = 7.8),
        axis.title = ggplot2::element_text(colour = "black", size = 10),
        plot.title = ggplot2::element_text(colour = "black", size = 12,
                                         margin = ggplot2::margin(b = 3)),
        plot.subtitle = ggplot2::element_text(colour = "black", size = 8,
                                            margin = ggplot2::margin(b = 4)),
        plot.caption = ggplot2::element_text(colour = "black", size = 8, hjust = 0),
        strip.text = ggplot2::element_text(colour = "black", size = 9),
        legend.text = ggplot2::element_text(colour = "black", size = 8),
        legend.title = ggplot2::element_text(colour = "black", size = 8),
        panel.grid.minor = ggplot2::element_blank(),
        panel.grid.major = ggplot2::element_line(colour = "#E7E7E7", linewidth = 0.23),
        panel.spacing.x = grid::unit(0.45, "cm"),
        plot.margin = ggplot2::margin(t = 4, r = 5, b = 4, l = 4),
        plot.background = ggplot2::element_rect(fill = "white", colour = NA),
        legend.position = "bottom"
      )
  }
  prozent <- function(x) paste0(format(round(x * 100), trim = TRUE), " %")
  zahl <- function(x, digits = 2) {
    if (!length(x) || !is.finite(x[1])) return("nicht schätzbar")
    formatC(x[1], digits = digits, format = "f", decimal.mark = ",")
  }
  ptext <- function(p) {
    if (!length(p) || !is.finite(p[1])) return("nicht schätzbar")
    if (p[1] < 0.0001) return("< 0,0001")
    zahl(p[1], 4)
  }
  csv <- function(x, name) {
    utils::write.csv2(as.data.frame(x), file.path(ausgabeordner, name),
                     row.names = FALSE, na = "NA", fileEncoding = "UTF-8")
  }
  txt <- function(x, name) {
    writeLines(enc2utf8(x), file.path(ausgabeordner, name), useBytes = TRUE)
  }
  bild <- function(p, name, width = 23, height = 15) {
    # Erst vollständig in eine temporäre Datei schreiben. Eine unvollständige
    # Grafik darf nicht als fertiges Ergebnis erscheinen.
    temp <- tempfile(pattern = "BA_Abbildung_", fileext = ".png")
    on.exit(unlink(temp), add = TRUE)
    ggplot2::ggsave(temp, plot = p, width = width, height = height,
                   units = "cm", dpi = 300, bg = "white")
    bytes <- readBin(temp, what = "raw", n = file.info(temp)$size)
    png_ende <- as.raw(c(0, 0, 0, 0, 73, 69, 78, 68, 174, 66, 96, 130))
    if (!identical(utils::tail(bytes, 12), png_ende)) {
      stop("Grafikexport unvollständig. ", name)
    }
    writeBin(bytes, file.path(ausgabeordner, name))
  }
  spalten <- function(x, needed, sheet) {
    missing <- setdiff(needed, names(x))
    if (length(missing)) stop("Im Blatt ", sheet, " fehlen Spalten. ",
                              paste(missing, collapse = ", "))
  }
  numerisch <- function(x, name) {
    z <- trimws(as.character(x))
    z[z %in% c("", "NA")] <- NA_character_
    n <- suppressWarnings(as.numeric(gsub(",", ".", z, fixed = TRUE)))
    if (any(!is.na(z) & (is.na(n) | !is.finite(n)))) {
      stop("Ungültiger Zahlenwert in ", name, ". Beispiele. ",
           paste(utils::head(unique(z[!is.na(z) & !is.finite(n)]), 4), collapse = ", "))
    }
    n
  }
  excel_datum <- function(x) {
    z <- trimws(as.character(x))
    res <- rep(as.Date(NA), length(z))
    numeric <- !is.na(z) & grepl("^[0-9]+(\\.[0-9]+)?$", z)
    res[numeric] <- as.Date(as.numeric(z[numeric]), origin = "1899-12-30")
    other <- which(!numeric & !is.na(z) & nzchar(z))
    for (i in other) {
      d <- as.Date(z[i], format = "%Y-%m-%d")
      if (is.na(d)) d <- as.Date(z[i], format = "%d.%m.%Y")
      res[i] <- d
    }
    res
  }
  lesen <- function(sheet) {
    if (!sheet %in% readxl::excel_sheets(datei)) stop("Das Blatt ", sheet, " fehlt.")
    as.data.frame(readxl::read_excel(datei, sheet = sheet, col_types = "text",
                                   na = c("", "NA")), stringsAsFactors = FALSE)
  }
  schluessel <- function(x, keys, name) {
    if (anyNA(x[, keys, drop = FALSE]) ||
        any(vapply(x[, keys, drop = FALSE], function(z) any(!nzchar(z)), logical(1)))) {
      stop("Ein Schlüssel fehlt in ", name, ".")
    }
    if (anyDuplicated(x[, keys, drop = FALSE])) stop("Doppelte Schlüssel in ", name, ".")
  }

  lade_tag45 <- function() {
    f <- lesen("05_Frass_long")
    r <- lesen("04_Reiser")
    spalten(f, c("reiser_id", "strauss_id", "flaeche_id", "apfelsorte", "datum",
                 "tage_seit_ausbringung", "frassstufe_reiser", "beobachtungsstatus"),
            "05_Frass_long")
    spalten(r, c("reiser_id", "apfelsorte"), "04_Reiser")
    schluessel(r, "reiser_id", "04_Reiser")
    f$tage_seit_ausbringung <- numerisch(f$tage_seit_ausbringung, "Tage seit Ausbringung")
    f$frassstufe_reiser <- numerisch(f$frassstufe_reiser, "Fraßstufe")
    d <- f[f$tage_seit_ausbringung == 45 & !is.na(f$tage_seit_ausbringung), ]
    schluessel(d, "reiser_id", "Tag 45")
    if (nrow(d) != 300) stop("An Tag 45 werden genau 300 Reiser erwartet. Gefunden. ", nrow(d))
    if (anyNA(d$frassstufe_reiser) || any(!d$frassstufe_reiser %in% 0:3)) {
      stop("An Tag 45 fehlt eine gültige Fraßstufe 0 bis 3.")
    }
    if (any(is.na(d$beobachtungsstatus) | d$beobachtungsstatus != "beobachtet")) {
      stop("An Tag 45 ist mindestens ein Reiser nicht als beobachtet gekennzeichnet.")
    }
    if (any(!d$flaeche_id %in% c("F1", "F2", "F3"))) stop("Unbekannte Fläche an Tag 45.")
    if (any(!d$apfelsorte %in% sortenfolge)) stop("Unbekannte Apfelsorte an Tag 45.")
    index <- match(d$reiser_id, r$reiser_id)
    if (anyNA(index)) stop("Zu mindestens einem Reiser fehlt der Stammdatensatz.")
    if (any(d$apfelsorte != r$apfelsorte[index])) stop("Sortenzuordnung widersprüchlich.")
    # Analysewerte haben Vorrang. Sie enthalten die 11 vereinbarten Mittelwerte.
    if ("durchmesser_cm_analyse" %in% names(r)) {
      dm <- numerisch(r$durchmesser_cm_analyse, "durchmesser_cm_analyse")
    } else if ("durchmesser_cm_gemessen" %in% names(r)) {
      dm <- numerisch(r$durchmesser_cm_gemessen, "durchmesser_cm_gemessen")
    } else stop("Keine Durchmesserspalte in 04_Reiser gefunden.")
    if ("durchmesser_cm_gemessen" %in% names(r)) {
      gemessen <- numerisch(r$durchmesser_cm_gemessen, "durchmesser_cm_gemessen")
      dm[is.na(dm)] <- gemessen[is.na(dm)]
    }
    d$durchmesser_cm_verwendet <- dm[index]
    if (anyNA(d$durchmesser_cm_verwendet) || any(d$durchmesser_cm_verwendet <= 0)) {
      stop("Ein Durchmesser fehlt. Die Analysewerte einschließlich der Mittelwerte werden benötigt.")
    }
    d$durchmesser_status <- if ("durchmesser_status" %in% names(r)) {
      r$durchmesser_status[index]
    } else rep("nicht_dokumentiert", nrow(d))
    d$datum <- excel_datum(d$datum)
    if (anyNA(d$datum) || length(unique(d$datum)) != 1) stop("Datum an Tag 45 nicht eindeutig.")
    d$apfelsorte <- factor(d$apfelsorte, levels = sortenfolge)
    d$flaeche_id <- factor(d$flaeche_id, levels = c("F1", "F2", "F3"))
    # Dieser Schlüssel verhindert, dass gleich nummerierte Sträuße
    # verschiedener Flächen als derselbe Strauß behandelt werden.
    d$strauss_gruppe <- interaction(d$flaeche_id, d$strauss_id, drop = TRUE)
    if (nlevels(d$strauss_gruppe) != 60 || any(table(d$strauss_gruppe) != 5)) {
      stop("Es werden 60 Sträuße mit jeweils fünf Reisern erwartet.")
    }
    if (any(table(d$strauss_gruppe, d$apfelsorte) != 1)) {
      stop("Nicht jeder Strauß enthält genau einen Reiser jeder Sorte.")
    }
    d$angenommen <- as.integer(d$frassstufe_reiser >= 1)
    d$stark_angenommen <- as.integer(d$frassstufe_reiser >= 2)
    d$durchmesser_01cm <- (d$durchmesser_cm_verwendet -
                            mean(d$durchmesser_cm_verwendet)) / 0.1
    # Eine eventuell zurückgehende Stufe wird nicht stillschweigend bereinigt.
    frueher <- f[f$tage_seit_ausbringung <= 45 & !is.na(f$tage_seit_ausbringung), ]
    maxima <- tapply(frueher$frassstufe_reiser, frueher$reiser_id,
                     function(v) if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE))
    if (any(maxima[d$reiser_id] > d$frassstufe_reiser, na.rm = TRUE)) {
      stop("Vor Tag 45 kam eine höhere Stufe als an Tag 45 vor. Bitte den Verlauf prüfen.")
    }
    d
  }

  warnliste <- list()
  diagnosen <- list()
  notiere_warnung <- function(quelle, text) {
    warnliste[[length(warnliste) + 1L]] <<- data.frame(
      quelle = quelle, warnung = text, stringsAsFactors = FALSE)
  }
  diagnose <- function(fit, name, n, error = "") {
    if (is.null(fit)) return(data.frame(
      modell = name, n = n, erfolgreich = FALSE, konvergiert = FALSE,
      singulaer = NA, extreme_fixeffekte = NA, inferenz_geeignet = FALSE,
      meldung = error, stringsAsFactors = FALSE))
    msg <- fit@optinfo$conv$lme4$messages
    opt <- fit@optinfo$conv$opt
    converged <- is.null(msg) && (is.null(opt) || all(opt == 0))
    singular <- lme4::isSingular(fit, tol = 1e-4)
    cm <- summary(fit)$coefficients
    extreme <- any(!is.finite(cm)) || any(abs(cm[, 1]) > 15) || any(cm[, 2] > 10)
    data.frame(modell = name, n = stats::nobs(fit), erfolgreich = TRUE,
               konvergiert = converged, singulaer = singular,
               extreme_fixeffekte = extreme,
               inferenz_geeignet = converged && !singular && !extreme,
               meldung = if (is.null(msg)) "keine Konvergenzmeldung" else paste(msg, collapse = " | "),
               stringsAsFactors = FALSE)
  }
  fit_logit <- function(formel, daten, name) {
    environment(formel) <- globalenv()
    error <- ""
    m <- withCallingHandlers(
      tryCatch(lme4::glmer(formel, data = daten, family = stats::binomial("logit"),
        control = lme4::glmerControl(optimizer = "bobyqa",
                                    optCtrl = list(maxfun = 200000))),
        error = function(e) { error <<- conditionMessage(e); NULL }),
      warning = function(w) {
        notiere_warnung(name, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
    info <- diagnose(m, name, nrow(daten), error)
    diagnosen[[length(diagnosen) + 1L]] <<- info
    if (!info$inferenz_geeignet) {
      message("Bitte Modelldiagnostik beachten. ", name)
    }
    list(modell = m, diagnose = info)
  }
  lrt <- function(reduziert, voll, name) {
    if (is.null(reduziert$modell) || is.null(voll$modell)) {
      return(data.frame(test = name, chisq = NA_real_, df = NA_real_,
                        p_wert = NA_real_, inferenz_geeignet = FALSE))
    }
    if (!identical(rownames(stats::model.frame(reduziert$modell)),
                   rownames(stats::model.frame(voll$modell)))) {
      stop("Der Modellvergleich verwendet unterschiedliche Beobachtungen.")
    }
    a <- stats::anova(reduziert$modell, voll$modell, test = "Chisq")
    data.frame(test = name, chisq = a$Chisq[2], df = a$Df[2],
               p_wert = a$`Pr(>Chisq)`[2],
               inferenz_geeignet = reduziert$diagnose$inferenz_geeignet &&
                 voll$diagnose$inferenz_geeignet)
  }
  koeffizienten <- function(fit, name) {
    if (is.null(fit$modell)) return(data.frame())
    a <- summary(fit$modell)$coefficients
    data.frame(modell = name, term = rownames(a), beta = a[, 1],
               standardfehler = a[, 2], odds_ratio = exp(a[, 1]),
               ci_unten = exp(a[, 1] - stats::qnorm(0.975) * a[, 2]),
               ci_oben = exp(a[, 1] + stats::qnorm(0.975) * a[, 2]),
               p_wald = a[, 4], inferenz_geeignet = fit$diagnose$inferenz_geeignet,
               row.names = NULL)
  }

  # Beim Start über Source erscheint jedes Mal eine neue Dateiauswahl.
  # Für automatische Prüfungen ist alternativ ein Dateipfad als Rscript-Argument möglich.
  argumente <- commandArgs(trailingOnly = TRUE)
  if (!interactive() && length(argumente)) {
    datei <- argumente[1]
  } else {
    message("Bitte die Excel-R-Masterdatei auswählen.")
    datei <- file.choose()
  }
  datei <- normalizePath(datei, winslash = "/", mustWork = TRUE)
  if (!grepl("\\.xlsx$", datei, ignore.case = TRUE)) stop("Bitte eine .xlsx-Masterdatei auswählen.")
  ausgabeordner <- file.path(dirname(datei), "R_Ergebnisse_Wallabstand_Tag45")
  if (dir.exists(ausgabeordner)) {
    ausgabeordner <- paste0(ausgabeordner, "_", format(Sys.time(), "%Y%m%d_%H%M%S"))
    original <- ausgabeordner
    i <- 1L
    while (dir.exists(ausgabeordner)) {
      ausgabeordner <- paste0(original, "_", i)
      i <- i + 1L
    }
  }
  if (!dir.create(ausgabeordner, recursive = TRUE)) stop("Ausgabeordner kann nicht angelegt werden.")
  message("Ergebnisse werden gespeichert in ", ausgabeordner)

  ablauf <- function() {

    # 1. Daten und Wallabstände prüfen.
    d <- lade_tag45()
    v <- lesen("06_Vegetation")
    spalten(v, c("flaeche_id", "strauss_id", "entfernung_schlagabraumwall_m"), "06_Vegetation")
    schluessel(v, c("flaeche_id", "strauss_id"), "06_Vegetation")
    v$entfernung_schlagabraumwall_m <- numerisch(v$entfernung_schlagabraumwall_m, "Wallabstand")
    lookup <- v[, c("flaeche_id", "strauss_id", "entfernung_schlagabraumwall_m")]
    d <- dplyr::left_join(d, lookup, by = c("flaeche_id", "strauss_id"))
    if (nrow(d) != 300 || anyNA(d$entfernung_schlagabraumwall_m) ||
        any(d$entfernung_schlagabraumwall_m < 0)) stop("Wallabstände fehlen oder sind ungültig.")
    d$flaeche_id <- factor(d$flaeche_id, levels = c("F1", "F2", "F3"))
    # Ein positiver Koeffizient bedeutet höhere Chancen pro einem Meter NÄHER.
    d$wall_naeher_1m <- mean(d$entfernung_schlagabraumwall_m) - d$entfernung_schlagabraumwall_m
    csv(d, "01_Analysedaten_Reiser_Tag45.csv")
    strauss <- dplyr::summarise(dplyr::group_by(d, flaeche_id, strauss_id),
      wallabstand_m = dplyr::first(entfernung_schlagabraumwall_m),
      n_reiser = dplyr::n(), n_angenommen = sum(angenommen),
      annahmerate = mean(angenommen), .groups = "drop")
    variation <- dplyr::summarise(dplyr::group_by(strauss, flaeche_id),
      n_straeusse = dplyr::n(), minimum_m = min(wallabstand_m),
      maximum_m = max(wallabstand_m), n_abstandswerte = dplyr::n_distinct(wallabstand_m),
      .groups = "drop")
    csv(strauss, "02_Annahme_und_Wallabstand_je_Strauss.csv")
    csv(variation, "03_Wallabstaende_je_Flaeche.csv")
    if (all(variation$n_abstandswerte < 2)) stop("Innerhalb der Flächen variiert der Wallabstand nicht.")

    # 2. Rohdaten darstellen. Jeder Punkt steht für einen Strauß.
    # Überlagerte Punkte werden durch ihre Größe als mehrere Sträuße erkennbar.
    p <- ggplot2::ggplot(strauss, ggplot2::aes(wallabstand_m, annahmerate)) +
      ggplot2::geom_count(ggplot2::aes(colour = flaeche_id), alpha = 0.8) +
      ggplot2::facet_wrap(~ flaeche_id, nrow = 1, labeller = flaechenbeschriftung) +
      ggplot2::scale_colour_manual(values = flaechenfarben, guide = "none") +
      ggplot2::scale_size_area(max_size = 4.7, name = "Sträuße am selben Punkt",
                              guide = ggplot2::guide_legend(nrow = 1)) +
      ggplot2::scale_y_continuous(labels = prozent, limits = c(0, 1), breaks = seq(0, 1, 0.2),
                                  expand = ggplot2::expansion(mult = c(0.10, 0.05))) +
      ggplot2::labs(title = "Annahme und Abstand zum Reisigwall",
        subtitle = "Beobachtete Annahme bis Tag 45. Ein Strauß enthält fünf Reiser.",
        x = "Abstand zum Reisigwall (m)", y = "Anteil angenommener Reiser") + thema()
    bild(p, "Abbildung_Wallabstand_beobachtet.png", width = 15.5, height = 7.3)

    # 3. Binomiales gemischtes Modell mit derselben Grundstruktur wie bisher.
    grund <- fit_logit(angenommen ~ apfelsorte + flaeche_id + durchmesser_01cm +
                        (1 | strauss_gruppe), d, "Grundmodell")
    wall <- fit_logit(angenommen ~ apfelsorte + flaeche_id + durchmesser_01cm +
                       wall_naeher_1m + (1 | strauss_gruppe), d, "Wallmodell")
    test <- lrt(grund, wall, "Zusammenhang zwischen Wallabstand und Annahme")
    csv(test, "04_Test_Wallabstand.csv")
    co <- koeffizienten(wall, "Wallmodell")
    csv(co, "05_Koeffizienten_Wallmodell.csv")
    effekt <- if (nrow(co)) co[co$term == "wall_naeher_1m", ] else data.frame()
    csv(effekt, "06_Effekt_pro_Meter_naeher.csv")
    saveRDS(list(grundmodell = grund$modell, wallmodell = wall$modell),
            file.path(ausgabeordner, "Modelle_Wallabstand.rds"))

    # 4. Modellkurven nur über die beobachteten Abstände der jeweiligen Fläche.
    # Die fünf Sorten werden auf der Wahrscheinlichkeitsskala gleich gewichtet.
    # Der Durchmesser wird auf seinen Gesamtmittelwert gesetzt. Der zufällige
    # Straußinterzept ist 0. Die Kurven integrieren nicht über die Straußvarianz.
    # Konfidenzgrenzen werden auf der Logitskala berechnet und bleiben in [0, 1].
    if (!is.null(wall$modell) && wall$diagnose$inferenz_geeignet) {
      m <- wall$modell
      beta <- lme4::fixef(m)
      V <- as.matrix(stats::vcov(m))
      kurven <- list()
      for (f in levels(d$flaeche_id)) {
        ds <- strauss$wallabstand_m[strauss$flaeche_id == f]
        xs <- seq(min(ds), max(ds), length.out = 80)
        for (x in xs) {
          neu <- data.frame(apfelsorte = factor(sortenfolge, levels = sortenfolge),
            flaeche_id = factor(rep(f, 5), levels = levels(d$flaeche_id)),
            durchmesser_01cm = 0,
            wall_naeher_1m = mean(d$entfernung_schlagabraumwall_m) - x)
          X <- stats::model.matrix(stats::delete.response(stats::terms(lme4::nobars(stats::formula(m)))), neu)
          X <- X[, names(beta), drop = FALSE]
          prob <- stats::plogis(drop(X %*% beta))
          pm <- mean(prob)
          grad <- colMeans(X * (prob * (1 - prob)))
          se_logit <- sqrt(drop(t(grad) %*% V %*% grad)) / (pm * (1 - pm))
          kurven[[length(kurven) + 1L]] <- data.frame(flaeche_id = f, wallabstand_m = x,
            wahrscheinlichkeit = pm,
            ci_unten = stats::plogis(stats::qlogis(pm) - stats::qnorm(0.975) * se_logit),
            ci_oben = stats::plogis(stats::qlogis(pm) + stats::qnorm(0.975) * se_logit))
        }
      }
      kurven <- dplyr::bind_rows(kurven)
      csv(kurven, "07_Modellkurven_Wallabstand.csv")
      p <- ggplot2::ggplot(kurven, ggplot2::aes(wallabstand_m, wahrscheinlichkeit)) +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = ci_unten, ymax = ci_oben, fill = flaeche_id), alpha = 0.16) +
        ggplot2::geom_line(ggplot2::aes(colour = flaeche_id), linewidth = 0.6) +
        ggplot2::geom_rug(data = strauss, ggplot2::aes(x = wallabstand_m),
                          inherit.aes = FALSE, sides = "b", alpha = 0.5) +
        ggplot2::facet_wrap(~ flaeche_id, nrow = 1, labeller = flaechenbeschriftung) +
        ggplot2::scale_colour_manual(values = flaechenfarben, guide = "none") +
        ggplot2::scale_fill_manual(values = flaechenfarben, guide = "none") +
        ggplot2::scale_y_continuous(labels = prozent, limits = c(0, 1)) +
        ggplot2::labs(title = "Annahmewahrscheinlichkeit und Wallabstand",
          subtitle = "Gleiche Sortenzusammensetzung und mittlerer Durchmesser. Band zeigt 95%-Konfidenzintervall.",
          x = "Abstand zum Reisigwall (m)", y = "Modelladjustierte\nAnnahmewahrscheinlichkeit",
          caption = "Kurven gelten für einen Straußinterzept von 0 und nur für den beobachteten Abstandsbereich.") + thema()
      bild(p, "Abbildung_Wallabstand_modelladjustiert.png", width = 15.5, height = 7.3)
    }

    # 5. Ergebnis in einfachen Worten zusammenfassen.
    richtung <- if (!nrow(effekt)) "Der Abstandseffekt konnte nicht geschätzt werden." else {
      if (effekt$odds_ratio > 1) "Die Schätzung weist auf höhere Annahmechancen näher am Wall hin." else {
        "Die Schätzung weist auf niedrigere Annahmechancen näher am Wall hin."
      }
    }
    befund <- if (!test$inferenz_geeignet) {
      "Modelldiagnostik auffällig. Die p-Werte und Modellkurven sind nicht als belastbarer Nachweis zu verwenden."
    } else if (test$p_wert < 0.05) {
      "Es besteht ein statistischer Hinweis auf einen Zusammenhang mit dem Wallabstand."
    } else "Kein statistisch nachweisbarer Abstandszusammenhang. Das beweist keinen fehlenden Einfluss."
    txt(c("WALLABSTAND UND ANNAHME BIS TAG 45", "",
      paste("Endpunkt", as.character(unique(d$datum))),
      paste("Reiser", nrow(d), "in", nrow(strauss), "Sträußen."),
      paste("Imputierte Durchmesser", sum(d$durchmesser_status == "imputiert", na.rm = TRUE)),
      "Annahme bedeutet Fraßstufe 1, 2 oder 3.",
      "Fläche, Apfelsorte und Durchmesser sind feste Effekte. Der Strauß ist ein Zufallseffekt.",
      "Wallabstand wird als linearer Zusammenhang auf der Logitskala geprüft.", "",
      paste("Likelihood-Ratio-Test. p =", ptext(test$p_wert)),
      if (nrow(effekt)) paste("Odds Ratio pro einem Meter näher.", zahl(effekt$odds_ratio),
        "mit 95%-Konfidenzintervall", zahl(effekt$ci_unten), "bis", zahl(effekt$ci_oben)) else "Effekt nicht schätzbar.",
      richtung, befund, "",
      "Odds Ratio ist ein Chancenverhältnis. Es ist kein Verhältnis der Annahmeraten.",
      "Der Vergleich gilt bei gleicher Fläche, Sorte und gleichem Durchmesser.",
      "Die Abstandsvariation ist auf einigen Flächen klein. Sie steht in 03_Wallabstaende_je_Flaeche.csv.",
      "Die Daten zeigen einen Zusammenhang, keine bewiesene Wirkung des Walls.",
      "Tests stehen in 04_Test_Wallabstand.csv. Der Effekt steht in 06_Effekt_pro_Meter_naeher.csv.",
      "Diagnostik steht in 91_Modelldiagnostik.csv. Warnungen stehen in 90_Warnungen.csv.",
      paste("Abbildungsschrift", schrift)), "00_Zusammenfassung.txt")

  }
  withCallingHandlers(
    tryCatch(ablauf(), error = function(e) {
      txt(c("Die Auswertung wurde nicht vollständig abgeschlossen.",
            conditionMessage(e)), "00_ABBRUCH.txt")
      stop(e)
    }, finally = {
      warnings <- if (length(warnliste)) dplyr::bind_rows(warnliste) else {
        data.frame(quelle = character(), warnung = character())
      }
      csv(warnings, "90_Warnungen.csv")
      if (length(diagnosen)) csv(dplyr::bind_rows(diagnosen), "91_Modelldiagnostik.csv")
      txt(utils::capture.output(utils::sessionInfo()), "99_R_SessionInfo.txt")
    }),
    warning = function(w) {
      notiere_warnung("Ablauf", conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  txt(c("Auswertung vollständig abgeschlossen.", as.character(Sys.time())),
      "98_Abgeschlossen.txt")
  message("Auswertung abgeschlossen. Ergebnisse liegen in ", ausgabeordner)
  message("Zuerst 00_Zusammenfassung.txt lesen. Warnungen stehen in 90_Warnungen.csv.")

})
