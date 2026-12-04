# Run 08, render Appendix A (pdf + html) and move outputs for every park
# Run from E:/MACpaca with run_appendix_A.bat

setwd("E:/MACpaca")
.libPaths("C:/Users/00116487/AppData/Local/Programs/R/R-4.5.1/library")

# Runner objects live in an attached environment so the scripts' rm(list = ls()) can't remove them
runner <- new.env()

local({
  log_file <- "r/run_appendix_A_log.txt"
  cat("Started", format(Sys.time()), "\n", file = log_file)

  say <- function(...) {
    msg <- paste0(format(Sys.time(), "%H:%M:%S"), "  ", ...)
    cat(msg, "\n", file = log_file, append = TRUE)
    message(msg)
  }

  # Scripts use rstudioapi to find their own folder - point it at the script being run
  library(rstudioapi)
  utils::assignInNamespace("getActiveDocumentContext", function(...) {
    list(id = "", path = getOption("cur_script"), contents = "", selection = list())
  }, ns = "rstudioapi")

  # No plot window
  options(device = function(...) grDevices::pdf(file = NULL))

  # Find quarto
  quarto_bin <- Sys.which("quarto")
  if (!nzchar(quarto_bin)) {
    cands <- c("C:/Program Files/RStudio/resources/app/bin/quarto/bin/quarto.exe",
               "C:/Program Files/Quarto/bin/quarto.exe")
    quarto_bin <- cands[file.exists(cands)][1]
  }
  say("Quarto: ", quarto_bin)

  # Scripts run in the global environment, as they would in RStudio
  run_script <- function(path) {
    options(cur_script = normalizePath(path, winslash = "/"))
    setwd("E:/MACpaca")
    withCallingHandlers(
      source(path, local = globalenv(), echo = FALSE),
      error = function(e) {
        calls <- vapply(sys.calls(), function(x) paste(deparse(x, nlines = 1), collapse = ""), "")
        cat("  traceback:", tail(calls, 12), sep = "\n    ", file = log_file, append = TRUE)
        cat("\n", file = log_file, append = TRUE)
      })
    setwd("E:/MACpaca")
  }

  parks <- list(
    list(park = "abrolhos_big-bank",     fish = TRUE,  qmd = "10_quarto.qmd", move = "11_move-pdf.R"),
    list(park = "abrolhos_clio-bank",    fish = TRUE,  qmd = "10_quarto.qmd", move = "11_move-pdf.R"),
    list(park = "abrolhos_shallow-bank", fish = TRUE,  qmd = "10_quarto.qmd", move = "11_move-pdf.R"),
    list(park = "eastern-recherche",     fish = TRUE,  qmd = "10_quarto.qmd", move = "11_move-pdf.R"),
    list(park = "geographe",             fish = TRUE,  qmd = "10_quarto.qmd", move = "11_move-pdf.R"),
    list(park = "ningaloo",              fish = TRUE,  qmd = "10_quarto.qmd", move = "11_move-pdf.R"),
    list(park = "ningaloo_npz02",        fish = TRUE,  qmd = "10_quarto.qmd", move = "11_move-pdf.R"),
    list(park = "sw-coast",              fish = TRUE,  qmd = "10_quarto.qmd", move = "11_move-pdf.R"),
    list(park = "swc_easternarm",        fish = TRUE,  qmd = "10_quarto.qmd", move = "11_move-pdf.R"),
    list(park = "swc_westernarm",        fish = TRUE,  qmd = "10_quarto.qmd", move = "11_move-pdf.R"),
    list(park = "swc_westernarm_npz05",  fish = FALSE, qmd = "09_quarto.qmd", move = "10_move-pdf.R")
  )

  main <- function() {
    for (p in parks) {
      dir <- file.path("r", p$park, "02_create-report_appendix-A-natural-values")

      # 08
      if (p$fish) {
        f08 <- list.files(dir, pattern = "^08_.*\\.R$", full.names = TRUE)
        res <- tryCatch({ run_script(f08); "OK" },
                        error = function(e) paste("ERROR:", conditionMessage(e)))
        say(p$park, " | 08 | ", res)
      }

      # Render pdf then html
      for (fmt in c("pdf", "html")) {
        setwd(file.path("E:/MACpaca", dir))
        out <- tryCatch(system2(quarto_bin, c("render", shQuote(p$qmd), "--to", fmt),
                                stdout = TRUE, stderr = TRUE),
                        error = function(e) paste("ERROR:", conditionMessage(e)))
        status <- attr(out, "status")
        setwd("E:/MACpaca")
        if (is.null(status) || status == 0) {
          say(p$park, " | render ", fmt, " | OK")
        } else {
          say(p$park, " | render ", fmt, " | FAILED (status ", status, ")")
          cat(tail(out, 25), sep = "\n", file = log_file, append = TRUE)
        }
      }

      # Move outputs
      res <- tryCatch({ run_script(file.path(dir, p$move)); "OK" },
                      error = function(e) paste("ERROR:", conditionMessage(e)))
      say(p$park, " | move | ", res)
    }
    say("Finished")
  }
}, envir = runner)

attach(runner, name = "runner")
rm(runner)
main()
