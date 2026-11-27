# stand-datum.R
#
# Laeuft vor jedem Render (project: pre-render in _quarto.yml) und schreibt das
# heutige Datum nach _variables.yml. Die Fusszeile zeigt es mit
# {{< var stand >}} an ("Stand: ..."), damit man sieht, wann die Seite zuletzt
# gebaut und veroeffentlicht wurde.

writeLines(
  c("# ERZEUGT von scripts/stand-datum.R (pre-render), nicht von Hand aendern.",
    paste0("stand: \"", format(Sys.Date(), "%d.%m.%Y"), "\"")),
  "_variables.yml", useBytes = TRUE)
