# ============================================================================
# Bachelorarbeit Aaron Sabas
# Ergänzungsanalyse 5: Tatsächlich beobachtete Fraßstellenzahlen an Tag 45
# Version: 30.08.2026
# ============================================================================
#
# Dieses Skript erzeugt zwei rein DESKRIPTIVE Abbildungen:
#
# 1. alle 300 Reiser einschließlich der nicht angenommenen Reiser mit 0
#    Fraßstellen;
# 2. nur die angenommenen Reiser mit mindestens einer Fraßstelle.
#
# In beiden Abbildungen bedeuten:
# - farbiger Punkt: tatsächlich beobachteter Einzelwert eines Reisers;
# - farbige Box: mittlere 50 % der beobachteten Werte (25.–75. Perzentil);
# - waagerechte Linie in der Box: Median;
# - Antennen: Werte bis höchstens 1,5 Interquartilsabstände von der Box;
# - weiße Raute mit schwarzem Rand: arithmetischer Mittelwert.
#
# Die Punkte werden NUR waagerecht voneinander getrennt. Ihre Höhe auf der
# y-Achse bleibt daher die tatsächlich beobachtete ganzzahlige
# Fraßstellenzahl. Es werden keine Modellschätzungen, Konfidenzintervalle,
# Signifikanztests oder imputierten Zielwerte dargestellt.
#
# Die Farben und die wesentlichen Formatparameter wurden aus den Excel-
# Diagrammen der Erfassungsprotokolle übernommen:
# - Cox Orange:        #156082
# - Kasseler Renette:  #E97132
# - Holsteiner Cox:    #196B24
# - Edelborsdorfer:    #0F9ED5
# - Elstar:            #A02B93
# - Schrift: Aptos Narrow, sofern auf dem Computer vorhanden
# - Diagrammtitel und Achsentitel: 14 pt
# - Achsenbeschriftung: 12 pt
#
# START:
# 1. Dieses Skript in RStudio öffnen.
# 2. Oben im Skriptfenster auf "Source" klicken.
# 3. BA_Datensatz_R_Master_aktualisiert.xlsx auswählen.
# 4. Die Dateien stehen danach im Ordner
#    R_Ergebnisse_Deskriptive_Frassstellen_Tag45 neben der Exceldatei.


# 1. Pakete -----------------------------------------------------------------

pakete <- c(
  "readxl",
  "dplyr",
  "ggplot2",
  "ggbeeswarm",
  "ragg",
  "systemfonts"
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
})


# 2. Datei auswählen und Daten einlesen -------------------------------------

datei <- file.choose()

ausgabeordner <- file.path(
  dirname(datei),
  "R_Ergebnisse_Deskriptive_Frassstellen_Tag45"
)
dir.create(ausgabeordner, showWarnings = FALSE, recursive = TRUE)

# Alle Excelspalten werden zunächst als Text eingelesen. Dadurch erzeugen
# gemischte Dokumentationsspalten keine readxl-Typwarnungen. Nur die hier
# benötigten Spalten werden anschließend gezielt in Zahlen umgewandelt.
frass <- read_excel(
  datei,
  sheet = "05_Frass_long",
  col_types = "text"
)

sortenfolge <- c(
  "Cox Orange",
  "Kasseler Renette",
  "Holsteiner Cox",
  "Edelborsdorfer",
  "Elstar"
)

sortenfarben_excel <- c(
  "Cox Orange" = "#156082",
  "Kasseler Renette" = "#E97132",
  "Holsteiner Cox" = "#196B24",
  "Edelborsdorfer" = "#0F9ED5",
  "Elstar" = "#A02B93"
)

frass <- frass |>
  mutate(
    tage_seit_ausbringung = as.numeric(tage_seit_ausbringung),
    frassstufe_reiser = as.integer(frassstufe_reiser),
    anzahl_frassstellen_kumulativ = as.integer(
      anzahl_frassstellen_kumulativ
    ),
    apfelsorte = factor(apfelsorte, levels = sortenfolge)
  )

endpunkt45 <- frass |>
  filter(tage_seit_ausbringung == 45) |>
  transmute(
    reiser_id,
    strauss_id,
    flaeche_id,
    apfelsorte,
    frassstufe_reiser,
    anzahl_frassstellen = anzahl_frassstellen_kumulativ,
    angenommen = frassstufe_reiser > 0
  ) |>
  arrange(apfelsorte, flaeche_id, strauss_id, reiser_id)


# 3. Automatische Datenprüfung ----------------------------------------------

if (nrow(endpunkt45) != 300 || n_distinct(endpunkt45$reiser_id) != 300) {
  stop("Tag 45 enthält nicht genau 300 eindeutige Reiser.")
}

if (any(is.na(endpunkt45$apfelsorte))) {
  stop("Mindestens eine Apfelsorte fehlt oder entspricht nicht der Sortenliste.")
}

if (any(is.na(endpunkt45$frassstufe_reiser))) {
  stop("An Tag 45 fehlt mindestens eine Fraßstufe.")
}

if (any(is.na(endpunkt45$anzahl_frassstellen))) {
  stop("An Tag 45 fehlt mindestens eine kumulative Fraßstellenzahl.")
}

if (any(endpunkt45$anzahl_frassstellen < 0)) {
  stop("Mindestens eine Fraßstellenzahl ist negativ.")
}

if (
  any(
    endpunkt45$angenommen !=
      (endpunkt45$anzahl_frassstellen > 0)
  )
) {
  stop(
    paste(
      "Widerspruch an Tag 45:",
      "Annahme nach Fraßstufe und positive Fraßstellenzahl stimmen nicht überein."
    )
  )
}

anzahl_angenommen <- sum(endpunkt45$angenommen)

if (anzahl_angenommen != 72) {
  message(
    "Hinweis: In der ausgewählten Masterdatei sind ",
    anzahl_angenommen,
    " statt 72 Reiser an Tag 45 angenommen. Das Skript verwendet die Dateiwerte."
  )
}


# 4. Deskriptive Tabellen ---------------------------------------------------

deskriptiv_nach_sorte <- function(daten) {
  daten |>
    group_by(apfelsorte) |>
    summarise(
      n_reiser = n(),
      summe_frassstellen = sum(anzahl_frassstellen),
      mittelwert = mean(anzahl_frassstellen),
      standardabweichung = sd(anzahl_frassstellen),
      minimum = min(anzahl_frassstellen),
      q1 = as.numeric(quantile(anzahl_frassstellen, 0.25)),
      median = median(anzahl_frassstellen),
      q3 = as.numeric(quantile(anzahl_frassstellen, 0.75)),
      maximum = max(anzahl_frassstellen),
      .groups = "drop"
    )
}

angenommene_reiser <- endpunkt45 |>
  filter(angenommen) |>
  droplevels()

deskriptiv_alle <- deskriptiv_nach_sorte(endpunkt45)
deskriptiv_angenommen <- deskriptiv_nach_sorte(angenommene_reiser)

haeufigkeit_alle <- endpunkt45 |>
  count(apfelsorte, anzahl_frassstellen, name = "n_reiser") |>
  group_by(apfelsorte) |>
  mutate(anteil_innerhalb_sorte = n_reiser / sum(n_reiser)) |>
  ungroup()

haeufigkeit_angenommen <- angenommene_reiser |>
  count(apfelsorte, anzahl_frassstellen, name = "n_reiser") |>
  group_by(apfelsorte) |>
  mutate(anteil_innerhalb_sorte = n_reiser / sum(n_reiser)) |>
  ungroup()

write.csv2(
  endpunkt45,
  file.path(ausgabeordner, "01_Rohdaten_alle_300_Reiser_Tag45.csv"),
  row.names = FALSE
)

write.csv2(
  angenommene_reiser,
  file.path(ausgabeordner, "02_Rohdaten_angenommene_Reiser_Tag45.csv"),
  row.names = FALSE
)

write.csv2(
  deskriptiv_alle,
  file.path(ausgabeordner, "03_Deskriptiv_alle_Reiser_je_Sorte.csv"),
  row.names = FALSE
)

write.csv2(
  deskriptiv_angenommen,
  file.path(
    ausgabeordner,
    "04_Deskriptiv_angenommene_Reiser_je_Sorte.csv"
  ),
  row.names = FALSE
)

write.csv2(
  haeufigkeit_alle,
  file.path(ausgabeordner, "05_Haeufigkeiten_alle_Reiser.csv"),
  row.names = FALSE
)

write.csv2(
  haeufigkeit_angenommen,
  file.path(ausgabeordner, "06_Haeufigkeiten_angenommene_Reiser.csv"),
  row.names = FALSE
)


# 5. Excel-ähnliches Abbildungsformat --------------------------------------

verfuegbare_schriften <- unique(systemfonts::system_fonts()$family)

if ("Aptos Narrow" %in% verfuegbare_schriften) {
  schriftart <- "Aptos Narrow"
} else if ("Aptos" %in% verfuegbare_schriften) {
  schriftart <- "Aptos"
} else {
  schriftart <- "Arial"
  message(
    "Aptos Narrow ist auf diesem Computer nicht installiert. ",
    "Für die Abbildungen wird Arial verwendet."
  )
}

theme_excel <- function() {
  theme(
    text = element_text(
      family = schriftart,
      colour = "black"
    ),
    plot.title = element_text(
      size = 14,
      face = "plain",
      hjust = 0.5,
      margin = margin(b = 5)
    ),
    plot.subtitle = element_text(
      size = 10,
      face = "plain",
      hjust = 0.5,
      margin = margin(b = 10)
    ),
    axis.title = element_text(
      size = 14,
      face = "plain"
    ),
    axis.text = element_text(
      size = 12,
      colour = "black"
    ),
    axis.text.x = element_text(
      angle = 25,
      hjust = 1,
      vjust = 1
    ),
    axis.ticks = element_blank(),
    axis.line = element_line(
      colour = "#D9D9D9",
      linewidth = 0.5
    ),
    panel.background = element_rect(
      fill = "white",
      colour = NA
    ),
    panel.grid.major.y = element_line(
      colour = "#D9D9D9",
      linewidth = 0.5
    ),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(
      fill = "white",
      colour = "#D9D9D9",
      linewidth = 0.5
    ),
    plot.caption = element_text(
      size = 9,
      hjust = 0,
      margin = margin(t = 7)
    ),
    legend.position = "none",
    plot.margin = margin(12, 16, 10, 12)
  )
}

erstelle_rohdatenabbildung <- function(
  daten,
  titel,
  untertitel,
  dateiname,
  untere_y_grenze
) {
  n_sorte <- daten |>
    count(apfelsorte, name = "n")

  n_zuordnung <- setNames(n_sorte$n, as.character(n_sorte$apfelsorte))

  achsenbeschriftung <- function(x) {
    paste0(x, "\n(n = ", n_zuordnung[as.character(x)], ")")
  }

  maximum_y <- max(daten$anzahl_frassstellen)

  p <- ggplot(
    daten,
    aes(x = apfelsorte, y = anzahl_frassstellen)
  ) +
    geom_boxplot(
      aes(fill = apfelsorte),
      width = 0.48,
      alpha = 0.20,
      colour = "#595959",
      linewidth = 0.65,
      outlier.shape = NA,
      show.legend = FALSE
    ) +
    ggbeeswarm::geom_quasirandom(
      aes(colour = apfelsorte),
      width = 0.34,
      varwidth = TRUE,
      alpha = 0.72,
      size = 2.3,
      show.legend = FALSE
    ) +
    stat_summary(
      fun = mean,
      geom = "point",
      shape = 23,
      size = 4.0,
      stroke = 0.9,
      colour = "black",
      fill = "white",
      show.legend = FALSE
    ) +
    scale_colour_manual(
      values = sortenfarben_excel,
      drop = FALSE
    ) +
    scale_fill_manual(
      values = sortenfarben_excel,
      drop = FALSE
    ) +
    scale_x_discrete(
      limits = sortenfolge,
      labels = achsenbeschriftung,
      drop = FALSE
    ) +
    scale_y_continuous(
      breaks = seq(untere_y_grenze, ceiling(maximum_y), by = 1),
      expand = expansion(add = c(0.35, 0.55))
    ) +
    coord_cartesian(
      clip = "off"
    ) +
    labs(
      title = titel,
      subtitle = untertitel,
      x = "Apfelsorte",
      y = "Fraßstellenzahl je Reiser [n]",
      caption = paste(
        "Punkte = einzelne Reiser; Box = 25.–75. Perzentil;",
        "Linie = Median; weiße Raute = arithmetischer Mittelwert"
      )
    ) +
    theme_excel()

  ggsave(
    filename = file.path(ausgabeordner, paste0(dateiname, ".png")),
    plot = p,
    device = ragg::agg_png,
    width = 26,
    height = 16,
    units = "cm",
    dpi = 300,
    bg = "white"
  )

  pdf_geraet <- if (capabilities("cairo")) {
    grDevices::cairo_pdf
  } else {
    grDevices::pdf
  }

  ggsave(
    filename = file.path(ausgabeordner, paste0(dateiname, ".pdf")),
    plot = p,
    device = pdf_geraet,
    width = 26,
    height = 16,
    units = "cm",
    bg = "white"
  )

  invisible(p)
}


# 6. Abbildungen erzeugen ---------------------------------------------------

abbildung_alle <- erstelle_rohdatenabbildung(
  daten = endpunkt45,
  titel = "Tatsächlich beobachtete Fraßstellenzahl je Reiser an Tag 45",
  untertitel = "Alle 300 Reiser einschließlich der nicht angenommenen Reiser mit 0 Fraßstellen",
  dateiname = "Abbildung_Rohdaten_Frassstellen_alle_300_Reiser",
  untere_y_grenze = 0
)

abbildung_angenommen <- erstelle_rohdatenabbildung(
  daten = angenommene_reiser,
  titel = "Tatsächlich beobachtete Fraßstellenzahl angenommener Reiser an Tag 45",
  untertitel = paste0(
    "Nur angenommene Reiser mit mindestens einer Fraßstelle (n = ",
    anzahl_angenommen,
    ")"
  ),
  dateiname = "Abbildung_Rohdaten_Frassstellen_nur_angenommene_Reiser",
  untere_y_grenze = 1
)


# 7. Verständliche Zusammenfassung -----------------------------------------

format_de <- function(x, stellen = 2) {
  formatC(
    x,
    digits = stellen,
    format = "f",
    decimal.mark = ","
  )
}

zeile_je_sorte <- function(tabelle) {
  paste0(
    as.character(tabelle$apfelsorte),
    ": n = ",
    tabelle$n_reiser,
    ", Mittelwert = ",
    format_de(tabelle$mittelwert),
    ", Median = ",
    format_de(tabelle$median),
    ", Spannweite = ",
    tabelle$minimum,
    "–",
    tabelle$maximum
  )
}

zusammenfassung <- c(
  "DESKRIPTIVE FRAßSTELLENZAHLEN AN TAG 45",
  "=========================================",
  "",
  paste0("Ausgewählte Masterdatei: ", normalizePath(datei)),
  paste0("Ausgabeordner: ", normalizePath(ausgabeordner)),
  "",
  "DATENGRUNDLAGE",
  "--------------",
  paste0("Alle Reiser an Tag 45: ", nrow(endpunkt45)),
  paste0("Davon angenommen: ", anzahl_angenommen),
  paste0(
    "Davon nicht angenommen: ",
    nrow(endpunkt45) - anzahl_angenommen
  ),
  "",
  "ALLE REISER EINSCHLIEẞLICH NULLEN",
  "----------------------------------",
  zeile_je_sorte(deskriptiv_alle),
  "",
  "NUR ANGENOMMENE REISER",
  "-----------------------",
  zeile_je_sorte(deskriptiv_angenommen),
  "",
  "ABBILDUNGEN RICHTIG LESEN",
  "--------------------------",
  paste(
    "Jeder farbige Punkt ist ein tatsächlich beobachteter Reiser.",
    "Die Punkte werden nur waagerecht auseinandergezogen; ihre y-Position",
    "ist nicht verändert."
  ),
  paste(
    "Die Box zeigt das 25.–75. Perzentil, die Linie in der Box den Median",
    "und die weiße Raute den arithmetischen Mittelwert."
  ),
  paste(
    "Die erste Abbildung beschreibt Fraßstellen je ausgebrachtem Reiser.",
    "Sie enthält die Nullen und verbindet deshalb Annahme und weitere",
    "Fraßintensität."
  ),
  paste(
    "Die zweite Abbildung beschreibt nur die weitere Fraßintensität unter",
    "bereits angenommenen Reisern. Dort kann kein Einzelwert kleiner als 1 sein."
  ),
  "",
  "WICHTIGE GRENZE",
  "----------------",
  paste(
    "Diese Ausgaben sind rein deskriptiv. Aus überlappenden Boxen oder",
    "Mittelwertunterschieden darf allein keine statistische Signifikanz",
    "abgeleitet werden. Dafür dienen die getrennten gemischten Modelle."
  ),
  "",
  "ABBILDUNGSFORMAT",
  "-----------------",
  paste0("Verwendete Schrift: ", schriftart),
  "Titel und Achsentitel: 14 pt; Achsenwerte: 12 pt.",
  "Schwarze Beschriftungen, Sortenfarben und graue Gitternetzlinien entsprechen den Excel-Diagrammen.",
  "Zu jeder Abbildung werden eine hochauflösende PNG- und eine PDF-Datei gespeichert."
)

writeLines(
  zusammenfassung,
  file.path(
    ausgabeordner,
    "00_Zusammenfassung_Deskriptive_Frassstellen_Tag45.txt"
  ),
  useBytes = TRUE
)

capture.output(
  sessionInfo(),
  file = file.path(ausgabeordner, "99_Sitzungsinformationen.txt")
)

message("Deskriptive Fraßstellenabbildungen abgeschlossen.")
message("Ergebnisse liegen in: ", ausgabeordner)
message(
  "Beginne mit der Datei 00_Zusammenfassung_Deskriptive_Frassstellen_Tag45.txt."
)
