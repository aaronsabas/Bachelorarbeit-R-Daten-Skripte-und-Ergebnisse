# Bachelorarbeit: Neue Annahmen und Wetter zwischen den Kontrollen
# --------------------------------------------------------------
# Datengrundlage: aktuelle R-Masterdatei mit 05_Frass_long und 12_Logger_Tag.
# Eine Erstannahme liegt vor, wenn ein Reiser zum ersten Mal Fraßstufe > 0 hat.
# Einheit der Wetteranalyse ist die Fläche × Kontrollintervall, nicht jede
# 15-Minuten-Messung oder jede wiederholte Reiserzeile.
#
# WICHTIGE ZEITLICHE NÄHERUNG
# Für das Intervall vom vorherigen bis zum aktuellen Kontrolldatum wird der
# Mittelwert der VOLLSTÄNDIGEN Kalendertage ab dem vorherigen Kontrolldatum
# bis einschließlich zum Tag VOR der aktuellen Kontrolle gebildet.
# Die genauen Uhrzeiten der Kontrollen liegen nicht vor. Damit enthält der
# erste eingeschlossene Kalendertag ggf. Messungen vor der vorherigen
# Kontrolle; der aktuelle Kontrolldatums-Tag ist dagegen ausgeschlossen.
# Bei einem mehrtägigen Abstand ist unbekannt, an welchem Tag Fraß begann.
# Der erste Abschnitt vom Ausbringungstag 15.05. bis zur ersten Kontrolle
# 16.05. wird ebenfalls gezählt. Als Ausgangszustand bei der Ausbringung
# wird für jeden neu gesteckten Reiser Fraßstufe 0 angenommen. Dies stimmt
# mit den 300 am 16.05. beobachteten Reisern mit Fraßstufe 0 überein.
# Alle Modelle sind deshalb explorativ und zeigen keine Kausalwirkung.

pakete <- c("readxl", "ggplot2")
fehlen <- pakete[!vapply(pakete, requireNamespace, logical(1), quietly = TRUE)]
if (length(fehlen)) {
  stop("Bitte zuerst installieren mit install.packages(c(",
       paste(sprintf('"%s"', fehlen), collapse = ", "), "))")
}

# Einmal das AUSGEFÜHRTE Skript mit 'Source' starten. Dann die R-Masterdatei wählen.
datei <- file.choose()
ausgabe <- file.path(dirname(datei), "R_Ergebnisse_Datenlogger_Zeitverlauf")
dir.create(ausgabe, showWarnings = FALSE, recursive = TRUE)

# Nur A:O einlesen. Die spätere Dokumentationsspalte W enthält gemischte
# Text-/Logikwerte und würde sonst die bekannten readxl-Typwarnungen auslösen.
frass <- readxl::read_excel(datei, sheet = "05_Frass_long",
                           range = readxl::cell_cols("A:O"))
logger <- readxl::read_excel(datei, sheet = "12_Logger_Tag")

benoetigt_frass <- c("flaeche_id", "reiser_id", "datum",
                    "beobachtungsstatus", "frassstufe_reiser")
benoetigt_logger <- c("flaeche_id", "datum", "n_messungen",
                     "temperatur_mittel_c", "luftfeuchte_mittel_pct",
                     "im_monitoringzeitraum", "vollstaendiger_tag")
if (!all(benoetigt_frass %in% names(frass)) ||
    !all(benoetigt_logger %in% names(logger))) {
  stop("Die gewählte Datei enthält nicht die erwarteten Blätter/Spalten der aktualisierten R-Masterdatei.")
}

frass$datum <- as.Date(frass$datum)
logger$datum <- as.Date(logger$datum)
frass <- frass[order(frass$flaeche_id, frass$reiser_id, frass$datum), ]
logger <- logger[order(logger$flaeche_id, logger$datum), ]

if (anyDuplicated(frass[c("reiser_id", "datum")]))
  stop("Ein Reiser kommt an einem Datum mehrfach vor.")
if (anyDuplicated(logger[c("flaeche_id", "datum")]))
  stop("Mehr als ein Tageswert pro Fläche und Datum.")
if (anyNA(frass$frassstufe_reiser) ||
    any(frass$beobachtungsstatus != "beobachtet")) {
  stop("Es gibt fehlende Fraßstufen oder nicht beobachtete Reiser. Bitte die Intervall-Logik vor einer Auswertung anpassen.")
}

# Erste positive Bonitur jedes Reisers, danach zählt derselbe Reiser nie erneut.
positiv <- frass[frass$frassstufe_reiser > 0, ]
erste <- positiv[!duplicated(positiv$reiser_id),
                 c("flaeche_id", "reiser_id", "datum", "frassstufe_reiser")]
names(erste)[names(erste) == "datum"] <- "erste_annahme_entdeckt_am"
names(erste)[names(erste) == "frassstufe_reiser"] <- "frassstufe_bei_erster_entdeckung"
utils::write.csv2(erste, file.path(ausgabe, "02_Erstannahmen_je_Reiser.csv"),
                  row.names = FALSE, fileEncoding = "UTF-8")

zeilen <- list()
k <- 0L
for (f in sort(unique(frass$flaeche_id))) {
  ff <- frass[frass$flaeche_id == f, ]
  termine <- sort(unique(ff$datum))
  if (length(termine) < 2L) stop("Zu wenige Termine auf ", f)
  erster_termin <- ff[ff$datum == termine[1], ]
  ausbringung <- as.Date("2026-05-15")
  if (termine[1] != ausbringung + 1L ||
      nrow(erster_termin) != 100L ||
      any(erster_termin$frassstufe_reiser != 0)) {
    stop("Ausbringung am 15.05. und erster Nullbefund am 16.05. nicht wie erwartet auf ", f)
  }
  jemals_positiv <- character()

  for (i in seq_along(termine)) {
    vorher <- if (i == 1L) ausbringung else termine[i - 1L]
    aktuell <- termine[i]
    a <- ff[ff$datum == aktuell, ]
    if (i == 1L) {
      # Kein zusätzlicher Excel-Rohwert. Null ist der Zustand unmittelbar
      # bei der Ausbringung eines unbefressenen neuen Reisers.
      v <- a
      v$frassstufe_reiser <- 0
    } else {
      v <- ff[ff$datum == vorher, ]
    }
    v <- v[order(v$reiser_id), ]
    a <- a[match(v$reiser_id, a$reiser_id), ]
    if (anyNA(a$reiser_id) || !identical(v$reiser_id, a$reiser_id))
      stop("Die Reiser-IDs passen zwischen zwei Kontrollen nicht zusammen.")

    im_risiko <- !(v$reiser_id %in% jemals_positiv) & v$frassstufe_reiser == 0
    n_risiko <- sum(im_risiko)
    n_neu <- sum(im_risiko & a$frassstufe_reiser > 0)
    jemals_positiv <- union(jemals_positiv,
                           a$reiser_id[a$frassstufe_reiser > 0])

    tage <- as.integer(aktuell - vorher)
    wetter <- logger[logger$flaeche_id == f &
                       logger$datum >= vorher & logger$datum < aktuell &
                       logger$im_monitoringzeitraum &
                       logger$vollstaendiger_tag, ]
    if (nrow(wetter) != tage || any(wetter$n_messungen != 96))
      stop("Unvollständige Wettertage zwischen ", vorher, " und ", aktuell,
           " auf ", f, ". Keine stille Ergänzung fehlender Wetterdaten.")
    if (n_neu > n_risiko || n_risiko <= 0) stop("Ungültige Risikomenge")

    k <- k + 1L
    zeilen[[k]] <- data.frame(
      flaeche_id = f,
      vorherige_kontrolle = vorher,
      aktuelle_kontrolle = aktuell,
      tag_seit_ausbringung = as.integer(aktuell - as.Date("2026-05-15")),
      tage_intervall = tage,
      reiser_im_risiko = n_risiko,
      erstmals_angenommen = n_neu,
      annahmen_pro_100_risikoreiser_tage = 100 * n_neu / (n_risiko * tage),
      temperatur_mittel_c = mean(wetter$temperatur_mittel_c),
      luftfeuchte_mittel_pct = mean(wetter$luftfeuchte_mittel_pct),
      wettertage = nrow(wetter)
    )
  }
}

intervalle <- do.call(rbind, zeilen)
row.names(intervalle) <- NULL
bis45 <- intervalle[intervalle$aktuelle_kontrolle <= as.Date("2026-06-29"), ]

# Diese Sollwerte gelten für die bisherige Masterdatei. Bei einer späteren
# Änderung des Monitorings müssen sie bewusst neu geprüft werden.
if (nrow(bis45) != 63L || sum(bis45$erstmals_angenommen) != 72L ||
    nrow(intervalle) != 67L || sum(intervalle$erstmals_angenommen) != 81L) {
  stop("Kontrolltermine oder Erstannahmen weichen von der geprüften Masterdatei ab.")
}

utils::write.csv2(bis45, file.path(ausgabe, "01_Intervalle_bis_Tag45.csv"),
                  row.names = FALSE, fileEncoding = "UTF-8")
utils::write.csv2(intervalle, file.path(ausgabe, "01_Intervalle_alle_Kontrollen.csv"),
                  row.names = FALSE, fileEncoding = "UTF-8")

# Die Abbildungen zeigen je Fläche und Kontrollintervall einen Punkt.
farben <- c(F1 = "#156082", F2 = "#E97132", F3 = "#196B24")
flaechenbeschriftung <- ggplot2::as_labeller(
  c(F1 = "Fläche 1", F2 = "Fläche 2", F3 = "Fläche 3")
)
untertitel <- paste(
  "Erstannahme ab Naschfraß (Stufe 1). Je Punkt ein Kontrollintervall pro Fläche.",
  "Gemeinsamer Zeitraum bis Tag 45 (29. Juni 2026).",
  sep = "\n"
)
formel_risikotage <- paste(
  "Erstannahmen je 100 Reiser-Risikotage = (100 × Erstannahmen im Intervall) / Reiser-Risikotage",
  "Reiser-Risikotage = Zahl der zu Intervallbeginn noch nicht angenommenen Reiser × Intervalllänge (Tage)",
  sep = "\n"
)
stil <- ggplot2::theme_minimal(base_size = 8.5, base_family = "sans") +
  ggplot2::theme(
    text = ggplot2::element_text(colour = "black"),
    axis.text = ggplot2::element_text(colour = "black", size = 7.8),
    axis.title = ggplot2::element_text(size = 10),
    axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 5)),
    axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 4)),
    plot.title = ggplot2::element_text(size = 12, margin = ggplot2::margin(b = 3)),
    plot.subtitle = ggplot2::element_text(size = 7.8, margin = ggplot2::margin(b = 4)),
    strip.text = ggplot2::element_text(size = 9, margin = ggplot2::margin(b = 3)),
    plot.caption.position = "plot",
    plot.caption = ggplot2::element_text(size = 7.8, hjust = 0, lineheight = 1.15,
                                        margin = ggplot2::margin(t = 5)),
    plot.margin = ggplot2::margin(t = 4, r = 5, b = 4, l = 4),
    panel.grid.minor = ggplot2::element_blank(),
    panel.grid.major = ggplot2::element_line(colour = "#E7E7E7", linewidth = 0.23),
    panel.spacing = grid::unit(0.45, "cm"),
    legend.position = "bottom",
    legend.title = ggplot2::element_text(size = 7.8),
    legend.text = ggplot2::element_text(size = 7.7)
  )

speichere_abbildung <- function(p, ziel) {
  p <- p +
    ggplot2::scale_colour_manual(values = farben, guide = "none") +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.08, 0.07))) +
    ggplot2::labs(
      y = "Erstannahmen je\n100 Reiser-Risikotage",
      subtitle = untertitel,
      caption = formel_risikotage
    ) +
    stil
  untereinander <- p +
    ggplot2::facet_wrap(~ flaeche_id, ncol = 1, labeller = flaechenbeschriftung)
  nebeneinander <- p +
    ggplot2::facet_wrap(~ flaeche_id, nrow = 1, labeller = flaechenbeschriftung)

  ggplot2::ggsave(file.path(ausgabe, paste0(ziel, ".png")), untereinander,
                  width = 15.5, height = 15.5, units = "cm", dpi = 300, bg = "white")
  ggplot2::ggsave(file.path(ausgabe, paste0(ziel, "_nebeneinander.png")), nebeneinander,
                  width = 15.5, height = 7.5, units = "cm", dpi = 300, bg = "white")
}

zeichne_zusammenhang <- function(dat, xspalte, xname, titel, ziel) {
  p <- ggplot2::ggplot(
    dat,
    ggplot2::aes(x = .data[[xspalte]], y = annahmen_pro_100_risikoreiser_tage,
                 colour = flaeche_id, size = tage_intervall)
  ) +
    ggplot2::geom_point(alpha = 0.85) +
    ggplot2::scale_size_continuous(
      range = c(1.5, 3.7), breaks = sort(unique(dat$tage_intervall)),
      guide = ggplot2::guide_legend(nrow = 1)
    ) +
    ggplot2::labs(x = xname, size = "Dauer des Kontrollintervalls (Tage)", title = titel)
  speichere_abbildung(p, ziel)
}

zeichne_zusammenhang(
  bis45, "temperatur_mittel_c", "Mittlere Temperatur im Kontrollintervall (°C)",
  "Erstannahmen und Temperatur", "Abbildung_Temperatur_und_neue_Annahmen"
)
zeichne_zusammenhang(
  bis45, "luftfeuchte_mittel_pct", "Mittlere relative Luftfeuchtigkeit im Kontrollintervall (%)",
  "Erstannahmen und relative Luftfeuchtigkeit", "Abbildung_Luftfeuchte_und_neue_Annahmen"
)

p_zeit <- ggplot2::ggplot(
  bis45,
  ggplot2::aes(x = aktuelle_kontrolle, y = annahmen_pro_100_risikoreiser_tage,
               colour = flaeche_id)
) +
  ggplot2::geom_line(linewidth = 0.55) +
  ggplot2::geom_point(size = 1.4) +
  ggplot2::scale_x_date(date_breaks = "2 weeks", date_labels = "%d.%m.") +
  ggplot2::labs(x = "Datum der Kontrolle", title = "Erstannahmen im zeitlichen Verlauf")
speichere_abbildung(p_zeit, "Abbildung_Zeitverlauf_neue_Annahmen")

# Ergänzende MODELLIERUNG: aggregierte binomiale Erstannahmen je Fläche und
# Kontrollintervall. Der cloglog-Link mit log(Intervalltage) als Offset nähert
# eine tägliche Erstannahmerate an. Die gemeinsame Saisonentwicklung wird mit
# einem natürlichen Spline beschrieben. Fläche wird als fester Effekt
# berücksichtigt. Temperatur und Luftfeuchte werden GETRENNT geprüft.
# Quasibinomial lässt zusätzliche Streuung zwischen den Intervallen zu.
# Serielle Abhängigkeit/andere zeitlich veränderliche Faktoren bleiben möglich.
modellieren <- function(dat, wetterspalte, schritt, dateiname) {
  d <- dat
  d$flaeche_id <- factor(d$flaeche_id, levels = c("F1", "F2", "F3"))
  d$wetter_einheit <- d[[wetterspalte]] / schritt
  d$nicht_neu <- d$reiser_im_risiko - d$erstmals_angenommen
  warnungen <- character()
  fit <- tryCatch(
    withCallingHandlers(
      stats::glm(
        cbind(erstmals_angenommen, nicht_neu) ~ flaeche_id +
          splines::ns(tag_seit_ausbringung, df = 3) + wetter_einheit +
          offset(log(tage_intervall)),
        family = stats::quasibinomial(link = "cloglog"), data = d
      ),
      warning = function(w) {
        warnungen <<- c(warnungen, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ), error = function(e) e
  )
  pfad <- file.path(ausgabe, dateiname)
  if (inherits(fit, "error")) {
    writeLines(c("Modell konnte nicht angepasst werden.", conditionMessage(fit), warnungen), pfad)
    return(data.frame(analyse = dateiname, intervalle = nrow(d),
                      erstannahmen = sum(d$erstmals_angenommen),
                      relativer_wert = NA_real_, untere_95 = NA_real_,
                      obere_95 = NA_real_, p_explorativ = NA_real_,
                      dispersion = NA_real_, konvergiert = FALSE,
                      anzahl_warnungen = length(warnungen)))
  }
  s <- summary(fit)
  b <- s$coefficients["wetter_einheit", "Estimate"]
  se <- s$coefficients["wetter_einheit", "Std. Error"]
  pspalte <- grep("^Pr\\(", colnames(s$coefficients), value = TRUE)
  p <- if (length(pspalte)) s$coefficients["wetter_einheit", pspalte[1]] else NA_real_
  q <- stats::qt(0.975, df = fit$df.residual)
  text <- c(
    "EXPLORATIVE AUSWERTUNG. Keine kausale Aussage und kein bestätigender p-Wert.",
    "Einheit: Fläche × Kontrollintervall; Erstannahme = erste Fraßstufe > 0.",
    "Wetter: Mittel vollständiger Tage vom vorherigen Kontrolldatum bis zum Tag vor der aktuellen Kontrolle.",
    paste("Faktor", wetterspalte, "je", schritt, "Einheiten."),
    paste("Intervalle:", nrow(d), " Erstannahmen:", sum(d$erstmals_angenommen)),
    paste("Konvergiert:", fit$converged, " Geschätzter Dispersionsfaktor:",
          signif(s$dispersion, 3)),
    paste("Relativer Hazard-Näherungswert:", signif(exp(b), 3)),
    paste("Näherungs-95%-Intervall:",
          paste(signif(exp(c(b - q * se, b + q * se)), 3), collapse = " bis ")),
    paste("Explorativer p-Wert:", signif(p, 3)),
    "AIC ist für ein Quasibinomial-Modell nicht definiert.",
    if (length(warnungen)) c("Warnungen:", warnungen) else "Keine Anpassungswarnungen.",
    "", "Vollständige Modellzusammenfassung:", capture.output(s)
  )
  writeLines(text, pfad, useBytes = TRUE)
  data.frame(analyse = dateiname, intervalle = nrow(d),
             erstannahmen = sum(d$erstmals_angenommen),
             relativer_wert = exp(b), untere_95 = exp(b - q * se),
             obere_95 = exp(b + q * se), p_explorativ = p,
             dispersion = s$dispersion, konvergiert = fit$converged,
             anzahl_warnungen = length(warnungen))
}

modelle <- rbind(
  modellieren(bis45, "temperatur_mittel_c", 5, "03_Modell_Temperatur_bis_Tag45.txt"),
  modellieren(bis45, "luftfeuchte_mittel_pct", 10, "03_Modell_Luftfeuchte_bis_Tag45.txt"),
  modellieren(intervalle, "temperatur_mittel_c", 5, "04_Modell_Temperatur_alle_Kontrollen.txt"),
  modellieren(intervalle, "luftfeuchte_mittel_pct", 10, "04_Modell_Luftfeuchte_alle_Kontrollen.txt")
)
utils::write.csv2(modelle, file.path(ausgabe, "03_04_Modelluebersicht_explorativ.csv"),
                  row.names = FALSE, fileEncoding = "UTF-8")

hinweise <- c(
  "Datenlogger und erstmals angenommene Reiser",
  "",
  "01_Intervalle_bis_Tag45.csv enthält 63 Fläche-Kontrollintervalle ab 15.05. bis 29.06.2026 und 72 Erstannahmen.",
  "01_Intervalle_alle_Kontrollen.csv enthält 67 Intervalle und 81 Erstannahmen. Fläche 2 endet weiter am 29.06.",
  "Die drei ersten Intervalle (15.05. bis 16.05.) haben jeweils 100 Reiser im Risiko und 0 neue Annahmen. Ausgangszustand bei Ausbringung ist Fraßstufe 0.",
  "02_Erstannahmen_je_Reiser.csv enthält für jeden jemals angenommenen Reiser den ersten positiven Kontrolltermin.",
  "Die Wettervariablen sind Mittelwerte während des vorherigen Kontrollintervalls. Die Uhrzeiten der Kontrolle und der genaue Fraßbeginn sind unbekannt.",
  "Tägliche Wetterwerte am Tag der aktuellen Kontrolle werden NICHT verwendet.",
  "Die Rate in den Abbildungen berücksichtigt die Zahl noch nicht angenommener Reiser und die Länge des Kontrollabstands.",
  "Die Quasibinomial-Modelle schätzen explorative zeitliche Assoziationen, getrennt für Temperatur und Luftfeuchte.",
  "Sie kontrollieren für Fläche und einen flexiblen allgemeinen Zeitverlauf. Sie trennen andere zeitlich wechselnde Einflussfaktoren nicht sicher vom Wetter.",
  "Ein Logger pro Fläche ist für diese zeitliche Frage brauchbar. Die eigenständigen Wetterverläufe und Kontrollintervalle sind die wesentliche Variation.",
  "Wiederholte Reiser innerhalb eines Kontrollintervalls und 15-Minuten-Messungen sind KEINE unabhängigen Wetter-Replikate.",
  "Serielle Abhängigkeit und der nur ungefähr bekannte Entstehungszeitpunkt können die Unsicherheit größer machen als die angegebenen Modellintervalle.",
  "Die letzten beiden Sätze sind wichtig für die Ergebnisdarstellung. p-Werte nicht als Beweis für einen Wettereffekt darstellen.",
  "Hohe Logger-Maxima über 42 °C können von der Aufstellung/Bestrahlung beeinflusst sein. Sensorhöhe und Abschirmung vor Interpretation von Extremwerten prüfen.",
  "",
  "Ausführung: In RStudio das Skript öffnen und Source anklicken. Einmal die aktualisierte Excel-Masterdatei wählen.",
  "Der Ergebnisordner entsteht neben der gewählten Masterdatei und verändert die anderen R-Ergebnisordner nicht."
)
writeLines(hinweise, file.path(ausgabe, "00_Lese_mich.txt"), useBytes = TRUE)
message("Fertig. Ergebnisse in: ", ausgabe)
