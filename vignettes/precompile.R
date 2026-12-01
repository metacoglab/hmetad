# Pre-compiled vignettes that require extensive model fitting
precompile_vignette <- function(vignette_name) {
  knitr::knit(
    paste0("vignettes/src/_", vignette_name, ".Rmd"),
    paste0("vignettes/", vignette_name, ".Rmd"),
    envir = new.env()
  )
}

tryCatch({
  devtools::install()
  precompile_vignette("categorical")
  precompile_vignette("response_specific")
}, finally = {
  ## remove figures directory
  if (dir.exists("vignettes/figure")) {
    unlink("vignettes/figure", recursive = TRUE)
  }

  ## re-load package
  devtools::uninstall()
  devtools::load_all()
})
