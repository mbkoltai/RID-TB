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

### plotting theme --------------------
standard_theme <- theme( # for publ plots
                        plot.title=element_text(hjust=0.5,size=22),
                        axis.text.x=element_text(size=15,angle=90,vjust=1/2),
                        axis.text.y=element_text(size=15),
                        axis.title.x=element_text(size=20),
                        axis.title.y=element_text(size=20),
                        strip.text=element_text(size=22),
                        legend.text=element_text(size=20),
                        legend.title=element_text(size=22),
                        text=element_text(family="sans") )


### functions -----------------
gamma_params <- function(mean, cv=0.15) {
  shape <- 1 / (cv^2)
  scale <- mean * cv^2
  list(shape=shape, scale=scale)
}

beta_params <- function(mean, cv=0.15) {
  var <- (cv*mean)^2
  alpha <- ((1 - mean) / var - 1/mean) * mean^2
  beta <- alpha * (1/mean - 1)
  list(alpha=alpha, beta=beta)
}

rgamma_cv <- function(mean, cv=0.15) {
  p <- gamma_params(mean, cv)
  rgamma(1, p$shape, scale=p$scale)
}

rbeta_cv <- function(mean, cv=0.15) {
  p <- beta_params(mean, cv)
  rbeta(1, p$alpha, p$beta)
}