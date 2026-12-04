source("renv/activate.R")

options(renv.config.startup.quiet = TRUE)
Sys.setenv(RENV_AUTOLOADER_ENABLED = "TRUE")

# easystats-Tabellen beim Rendern auf 2 Stellen runden.
# Sonst druckt df-print (kable/paged) sie als rohen data.frame mit vielen
# Nachkommastellen. Für jede Klasse mit print_md-Methode (parameters,
# performance, effectsize, bayestestR, correlation, ...) wird nach dem Laden
# des Pakets eine knit_print-Methode registriert. Gewöhnliche data.frames,
# Matrizen und Tabellen bleiben unberührt.
local({
  pakete <- c("parameters", "performance", "effectsize", "bayestestR",
              "correlation", "modelbased", "datawizard")
  ausnahmen <- c("data.frame", "matrix", "array", "table", "default", "rules",
                 "report_sample", "easystats_cites", "easystats_downloads",
                 "data_codebook", "dw_data_peek")
  registrieren <- function(...) {
    klassen <- sub("^print_md\\.", "", as.character(utils::methods("print_md")))
    klassen <- setdiff(sub("\\*$", "", klassen), ausnahmen)
    for (k in klassen) {
      registerS3method("knit_print", k, function(x, ...) {
        tab <- tryCatch(insight::print_md(x, digits = 2),
                        error = function(e) insight::print_md(x))
        knitr::knit_print(tab, ...)
      }, envir = asNamespace("knitr"))
    }
  }
  for (p in pakete) setHook(packageEvent(p, "onLoad"), registrieren)
})
