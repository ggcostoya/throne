## Package startup message ##

# show a short banner when the package is attached in an interactive session;
# it can be hidden with suppressPackageStartupMessages(library(throne))
.onAttach <- function(libname, pkgname){
  if(!interactive()){return(invisible())}
  packageStartupMessage(startup_message(use_colour()))
}

# text of the startup banner, coloured with the magma palette when `colour`
startup_message <- function(colour = FALSE){

  # thermal gradient on both sides of the package name (cold to hot and back)
  blocks <- c("\u2581", "\u2582", "\u2583", "\u2585", "\u2586", "\u2587")
  magma <- c(53, 90, 126, 168, 209, 222) # 256-colour codes along magma
  paint <- function(text, code){
    if(colour){paste0("\033[38;5;", code, "m", text, "\033[39m")}else{text}
  }
  left <- paste(mapply(paint, blocks, magma), collapse = "")
  right <- paste(mapply(paint, rev(blocks), rev(magma)), collapse = "")
  bold <- function(text){if(colour){paste0("\033[1m", text, "\033[22m")}else{text}}

  version <- as.character(utils::packageVersion("throne"))
  title <- paste0("  ", left, " ", bold(paste("throne", version)), " ", right)

  lines <- c(title,
             "  thermal landscapes from drones + OTMs",
             "  Guide: https://ggcostoya.github.io/throne/",
             "  Cite:  citation(\"throne\")")
  return(paste(lines, collapse = "\n"))
}

# can the console show ANSI colours? (off with the NO_COLOR convention, in dumb
# terminals and when messages are not going to a terminal)
use_colour <- function(){
  if(nzchar(Sys.getenv("NO_COLOR"))){return(FALSE)}
  if(identical(Sys.getenv("RSTUDIO"), "1")){return(TRUE)}
  if(identical(Sys.getenv("TERM"), "dumb")){return(FALSE)}
  return(isatty(stderr()))
}
