# make-quiz-posts.R
#
# Stellt Posts auf exams2forms-Quiz um (Funktion quiz() in specifics/quiz.R).
# Pro Post posts/<slug>/:
#   - die Aufgabe <name>.<rmd|qmd|Rmd> wird zu _<name>.<endung> umbenannt
#     (Quarto rendert Dateien mit "_" am Anfang nicht selbst),
#   - daneben entsteht der Wrapper <name>.qmd mit dem YAML-Kopf der Aufgabe
#     (ohne ex*-Felder), der die Aufgabe per quiz() einbindet.
# Die Ausgabe bleibt posts/<slug>/<name>.html -> URLs aendern sich nicht.
#
# Aufruf (vom Projektroot):
#   Rscript scripts/make-quiz-posts.R            # Posts aus quiz/auswahl.txt ("*" = alle)
#   Rscript scripts/make-quiz-posts.R --alle     # alle Posts
#
# Wird von sync_datenwerk.R --apply (06_aufgabensammlung) automatisch aufgerufen.
# Der Sync laesst Wrapper und _-Datei in Ruhe und kopiert eine geaenderte Aufgabe
# direkt nach _<name>; neue Posts kommen als Original und werden hier umgestellt.
# Aendert sich Aufgabe oder specifics/quiz.R, aendert sich der Stand im Wrapper
# (Kommentar + cache.extra), damit freeze und knitr-Cache neu rechnen.
#
# Ausnahmen (bleiben unveraendert): quiz/ausnahmen.yml sowie alle Aufgaben mit
# `execute: eval: false` im YAML-Kopf (quiz() fuehrt Code immer aus).

stopifnot(file.exists("_quarto.yml"), dir.exists("posts"))
marker <- "ERZEUGT von scripts/make-quiz-posts.R"

alle <- "--alle" %in% commandArgs(trailingOnly = TRUE)
slugs <- if (alle) {
  list.dirs("posts", full.names = FALSE, recursive = FALSE)
} else {
  s <- trimws(readLines("quiz/auswahl.txt", encoding = "UTF-8", warn = FALSE))
  s <- s[nzchar(s) & !startsWith(s, "#")]
  if ("*" %in% s) list.dirs("posts", full.names = FALSE, recursive = FALSE) else s
}
ausnahmen <- if (file.exists("quiz/ausnahmen.yml")) names(yaml::read_yaml("quiz/ausnahmen.yml")) else character()

ist_wrapper <- function(f) any(grepl(marker, readLines(f, n = 40, warn = FALSE), fixed = TRUE))

yaml_kopf <- function(x) {
  # fuehrende Leerzeilen vor dem ersten "---" tolerieren (z. B. adjustieren1b)
  start <- which(nzchar(trimws(x)))[1]
  ende <- which(trimws(x) == "---")
  if (!is.na(start) && length(ende) >= 2 && ende[1] == start) x[(start + 1):(ende[2] - 1)] else character()
}

# YAML 1.2 (Quarto): Wahrheitswerte als true/false, nicht yes/no
yaml12 <- list(logical = function(x) structure(ifelse(x, "true", "false"), class = "verbatim"))

seed_von <- function(s) sum(utf8ToInt(s) * seq_along(utf8ToInt(s))) %% 100000
md5_quiz <- substr(unname(tools::md5sum("specifics/quiz.R")), 1, 12)

stats <- c(erzeugt = 0, unveraendert = 0, uebersprungen = 0)
for (slug in slugs) {
  dir <- file.path("posts", slug)
  if (!dir.exists(dir)) { message("fehlt: ", slug); next }
  if (slug %in% ausnahmen) { stats["uebersprungen"] <- stats["uebersprungen"] + 1; next }

  dateien <- list.files(dir, pattern = "\\.(qmd|rmd|Rmd)$")
  seiten <- dateien[!startsWith(dateien, "_")]
  seiten <- seiten[!vapply(file.path(dir, seiten), ist_wrapper, logical(1))]

  if (length(seiten) == 1) {
    # Original (neu oder nach Sync wiederhergestellt) -> zu _<name> umbenennen
    quelle <- paste0("_", seiten)
    file.rename(file.path(dir, seiten), file.path(dir, quelle))
  } else if (length(seiten) == 0) {
    quelle <- dateien[startsWith(dateien, "_")]
    if (length(quelle) != 1) { message("keine eindeutige Aufgabe: ", slug); next }
  } else {
    message("mehrere Seiten, uebersprungen: ", slug); next
  }

  pfad <- file.path(dir, quelle)
  x <- sub("\r$", "", readLines(pfad, encoding = "UTF-8", warn = FALSE))
  if (!any(grepl("^extype:", x))) {
    message("kein extype, zurueckbenannt: ", slug)
    file.rename(pfad, file.path(dir, sub("^_", "", quelle)))
    next
  }

  kopf <- tryCatch(yaml::yaml.load(paste(yaml_kopf(x), collapse = "\n")), error = function(e) list())
  # execute: eval: false -> Aufgabe soll ohne Ausfuehrung erscheinen; quiz() wuerde
  # den Code ueber R/exams trotzdem ausfuehren -> klassisch lassen
  if (isFALSE(kopf$execute$eval)) {
    message("eval: false, zurueckbenannt: ", slug)
    stats["uebersprungen"] <- stats["uebersprungen"] + 1
    file.rename(pfad, file.path(dir, sub("^_", "", quelle)))
    wrapper_alt <- file.path(dir, sub("^_(.*)\\.(rmd|Rmd|qmd)$", "\\1.qmd", quelle))
    if (wrapper_alt != file.path(dir, sub("^_", "", quelle)) && file.exists(wrapper_alt) &&
        ist_wrapper(wrapper_alt)) file.remove(wrapper_alt)
    next
  }
  kopf <- kopf[!grepl("^ex[a-z]+$", names(kopf))]
  if (is.null(kopf$title)) kopf$title <- slug

  stand <- paste0(unname(tools::md5sum(pfad)), "-", md5_quiz)
  wrapper <- c(
    "---",
    strsplit(sub("\n$", "", yaml::as.yaml(kopf, handlers = yaml12)), "\n", fixed = TRUE)[[1]],
    "---",
    "",
    paste0("<!-- ", marker, ", nicht von Hand aendern. -->"),
    paste0("<!-- quelle: ", quelle, " | stand: ", stand, " -->"),
    "",
    "```{r}",
    "#| include: false",
    "#| cache: false",
    "root <- Sys.getenv(\"QUARTO_PROJECT_DIR\", unset = normalizePath(\"../..\"))",
    "source(file.path(root, \"specifics\", \"quiz.R\"))",
    "```",
    "",
    "```{r}",
    "#| echo: false",
    "#| results: asis",
    paste0("#| cache.extra: \"", stand, "\""),
    paste0("quiz(\"", quelle, "\", seed = ", seed_von(slug), ")"),
    "```"
  )
  ziel <- file.path(dir, sub("^_(.*)\\.(rmd|Rmd|qmd)$", "\\1.qmd", quelle))
  if (file.exists(ziel) && identical(readLines(ziel, encoding = "UTF-8", warn = FALSE), wrapper)) {
    stats["unveraendert"] <- stats["unveraendert"] + 1
  } else {
    writeLines(wrapper, ziel, useBytes = TRUE)
    stats["erzeugt"] <- stats["erzeugt"] + 1
  }
}
print(stats)
