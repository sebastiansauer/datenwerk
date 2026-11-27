# listing-bilder.R
#
# Laeuft nach jedem Render (project: post-render in _quarto.yml).
#
# Problem: quiz() bettet Abbildungen als data:-URI ein. Das Listing auf der
# Startseite nimmt das erste Bild eines Posts als Vorschau, setzt aber den
# Post-Pfad davor ("posts/<slug>/data:image/png;base64,...") und normalisiert
# die URI wie einen Pfad ("//" -> "/"), was die Base64-Daten zerstoert.
# Folge: leere Vorschaubilder und eine riesige index.html.
#
# Loesung: Fuer jede solche URI in den Listing-Seiten (HTML/XML im Wurzel-
# verzeichnis der Ausgabe) das passende, unversehrte Bild aus der Post-Seite
# docs/posts/<slug>/*.html holen, als posts/<slug>/vorschau-<hash>.<typ>
# speichern und den Link darauf umbiegen.

ausgabe <- Sys.getenv("QUARTO_PROJECT_OUTPUT_DIR", unset = "docs")
if (!dir.exists(ausgabe)) quit(save = "no")

b64 <- "[A-Za-z0-9+/=]+"
muster <- paste0("posts/([^/\"'<>[:space:]]+)/data:image/([a-z+]+);base64,", b64)

lies <- function(f) readChar(f, file.size(f), useBytes = TRUE)

# Unversehrte Bilder eines Posts: Base64-Daten, benannt nach "//"-normalisierter Form
post_bilder <- function(slug) {
  seiten <- list.files(file.path(ausgabe, "posts", slug), pattern = "\\.html$", full.names = TRUE)
  uris <- unlist(lapply(seiten, function(f)
    regmatches(lies(f), gregexpr(paste0("data:image/[a-z+]+;base64,", b64), lies(f), useBytes = TRUE))[[1]]))
  daten <- sub("^.*;base64,", "", uris)
  stats::setNames(daten, gsub("/{2,}", "/", daten))
}

for (seite in list.files(ausgabe, pattern = "\\.(html|xml)$", full.names = TRUE)) {
  txt <- lies(seite)
  treffer <- unique(regmatches(txt, gregexpr(muster, txt, useBytes = TRUE))[[1]])
  if (length(treffer) == 0) next
  ok <- 0
  for (t in treffer) {
    slug <- sub(muster, "\\1", t, useBytes = TRUE)
    endung <- sub("\\+.*$", "", sub(muster, "\\2", t, useBytes = TRUE))   # svg+xml -> svg
    kaputt <- sub("^.*;base64,", "", t)
    kandidaten <- post_bilder(slug)
    daten <- kandidaten[names(kandidaten) == kaputt][1]
    if (is.na(daten)) {
      # nicht zuordenbar -> Link unveraendert lassen
      warning("listing-bilder.R: kein passendes Bild in posts/", slug, call. = FALSE)
      next
    }
    name <- paste0("vorschau-", substr(digest::digest(daten, algo = "md5", serialize = FALSE), 1, 8),
                   ".", endung)
    ziel <- file.path(ausgabe, "posts", slug, name)
    if (!file.exists(ziel)) writeBin(base64enc::base64decode(daten), ziel)
    txt <- gsub(t, paste0("posts/", slug, "/", name), txt, fixed = TRUE, useBytes = TRUE)
    ok <- ok + 1
  }
  writeChar(txt, seite, eos = NULL, useBytes = TRUE)
  message("listing-bilder.R: ", ok, "/", length(treffer), " Vorschaubild(er) in ", basename(seite))
}
