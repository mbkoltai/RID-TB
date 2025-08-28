### libraries --------------
l_packs <- list()
l_packs$packages <- c("tidyverse", "tools","tictoc"
                      # "zoo", 
                      # "deSolve", "nleqslv", "rootSolve",
                      # "matlib", "Matrix", "limSolve",
                      # "tmvtnorm", "MASS","lhs", "coda",
                      # "httr", 
                      # "socialmixr", "wpp2019"
                      )

# Check and install missing packages
l_packs$installed <- l_packs$packages %in% installed.packages()[,"Package"]
if (any(!l_packs$installed)) {
  install.packages(l_packs$packages[!l_packs$installed])
}

# Load the packages
lapply(l_packs$packages, library, character.only = TRUE)
rm(l_packs)

# package conflicts
conflicted::conflict_prefer(name = "select", winner="dplyr",quiet=T)
conflicted::conflict_prefer("filter", "dplyr",quiet=T)
conflicted::conflict_prefer("lag", "dplyr",quiet=T)

# parsing command line arguments
if (F) {
if (!exists("parse_args")) { 
parse_args <- function(args) {
  # Split each argument at '=' and create a named list
  arg_list <- strsplit(args, "=")
  arg_names <- sapply(arg_list, `[`, 1)
  arg_vals_raw <- sapply(arg_list, `[`, 2)
  
  # Convert only numeric-looking values to numeric
  arg_vals <- lapply(arg_vals_raw, function(val) {
    if (grepl("^[+-]?[0-9.]+([eE][+-]?[0-9]+)?$", val)) {
      as.numeric(val)
    } else {
      val
    }
  })
  
  return(setNames(arg_vals, arg_names))
    }
  }
}