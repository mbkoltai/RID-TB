### libraries --------------
l_packs <- list()
l_packs$packages <- c("tidyverse", "tools","tictoc", "cowplot", "haven"
                      )
                      # "zoo", 
                      # "deSolve", "nleqslv", "rootSolve",
                      # "matlib", "Matrix", "limSolve",
                      # "tmvtnorm", "MASS","lhs", "coda",
                      # "httr", 
                      # "socialmixr", "wpp2019"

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
l_plot=list()
l_plot$standard_theme <- theme( # for publ plots
                        plot.title=element_text(hjust=0.5,size=22),
                        axis.text.x=element_text(size=15,angle=90,vjust=1/2),
                        axis.text.y=element_text(size=15),
                        axis.title.x=element_text(size=20),
                        axis.title.y=element_text(size=20),
                        strip.text=element_text(size=22),
                        legend.text=element_text(size=20),
                        legend.title=element_text(size=22),
                        text=element_text(family="sans") )

# discrete axes
show_every_nth = function(n) {
  return(function(x) {x[c(TRUE, rep(FALSE, n - 1))]})
}


# set inputs
set_file_path <- function(list_file_prop,
                          base_folder = "new",
                          subfolder   = "default",
                          file        = "main") {
  
  list_file_prop$base_folder    <- list_file_prop$base_folders[[base_folder]]
  list_file_prop$subfolder_name <- list_file_prop$subfolders[[subfolder]]
  list_file_prop$file_name      <- list_file_prop$files[[file]]
  
  list_file_prop$file_path <- file.path(
    "files_for_figs",
    list_file_prop$base_folder,
    list_file_prop$subfolder_name,
    list_file_prop$file_name )
  
  if (file.exists(list_file_prop$file_path)) {
    paste0("input exists:") }
  
  list_file_prop
}



# create path to save
make_save_path <- function(filename, filepath_pars, include_file_sub = F) {
  save_sub <- if (filepath_pars$subfolder_name == "") {"default"} else {
    filepath_pars$subfolder_name}
  
  parts <- c("output/full_cea_model", filepath_pars$base_folder, save_sub)
  
  if (include_file_sub) {
    output_subfolder <- filepath_pars$file_name %>%
      gsub("all_results_single_incremental_case|\\.csv|_", "", .) %>%
      {if (nchar(.) == 0) "default" else .}
    parts <- c(parts, output_subfolder)
  }
  
  do.call(file.path, as.list(c(parts, filename)))
}

# simple_cea_flag=F
if (!exists("simple_cea_flag")) {
  paste0("simple_cea_flag doesnt exist, setting it to F"); simple_cea_flag=F}
print(paste0("simple_cea_flag: ",simple_cea_flag ))
if (simple_cea_flag) {
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### functions -----------------

# gamma distrib estimation  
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


#   with(
#   list(l_par_sample=with(list(cv=0.05),
# list(
#   cost = lapply(
#     c(CTb_unitcost=10, IGRA_unitcost=10, appointm_1st=31.5,
#       appointm_2nd_neg=19.2, appointm_2nd_pos=50.9),
#     \(m) rgamma_cv(m, cv) ),
#   
#   test_perf = list(
#     sensit = lapply(c(CTb=0.728, IGRA=0.8077), \(m) rbeta_cv(m, cv)),
#     specif = lapply(c(CTb=0.8351, IGRA=0.5584), \(m) rbeta_cv(m, cv)),
#     PPV = lapply(c(CTb=0.0395, IGRA=0.0168), \(m) rbeta_cv(m, cv/10)),
#     NPV = lapply(c(CTb=0.997, IGRA=0.9968), \(m) rbeta_cv(m, cv/10)) ),
#   
#   QALYs = lapply(c(active_TB=0.72, TB_treatm=0.82), \(m) rbeta_cv(m, cv)),
#   
#   CFR_active_TB=rbeta_cv(0.1, cv),
#   remaining_life_yrs=rgamma_cv(40, cv),
#   secondary_TB_ratio=rbeta_cv(0.2, cv),
#   attrit_rate_screening=rbeta_cv(0.1, cv),
#   TPT_uptake=rbeta_cv(0.45, cv),
#   LTBI_treat_compl=rbeta_cv(0.75, cv),
#   LTBI_treat_effic=rbeta_cv(0.67, cv),
#   LTBI_treatm_dur=rgamma_cv(0.5, cv),
#   LTBI_treatm_cost=rgamma_cv(400, cv),
#   active_TB_treatm_cost=1700,
#   prevalence=rbeta_cv(0.02, cv) ) ) ), 
#   # calc CEA
#   fcn_cea_calc_l_par(l_par_sample)      )$cea_summ %>%
#   mutate(k_it=k_par)


### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# function to calculate cost-eff measures

fcn_cea_calc_l_par <- function(list_par,test_names=c("IGRA", "CTb")) {
  
  with(list_par, {
  # helper function to calculate proportion positive and test costs
  calc_test_values <- function(test_name) {
    prop_posit <- prevalence*test_perf$sensit[[test_name]] + 
                  (1-prevalence)*(1-test_perf$specif[[test_name]])
    test_cost <- cost[[paste0(test_name,"_unitcost")]] + 
                 cost$appointm_1st + # first appointment
                 return_rate_2nd_app[[test_name]]*( 
                        prop_posit*cost$appointm_2nd$pos[[test_name]] +
                        (1-prop_posit)*cost$appointm_2nd$neg[[test_name]] )
    list(prop_posit=prop_posit,test_cost=test_cost)
  }
  
  PPV=NPV=list()
  for (k_test_name in test_names) {
    sensit <- test_perf$sensit[[k_test_name]]
    specif <- test_perf$specif[[k_test_name]]
  PPV[[k_test_name]] <- (sensit*prevalence)/(sensit*prevalence+(1-specif)*(1-prevalence))
  NPV[[k_test_name]] <- (specif * (1-prevalence))/((1-sensit)*prevalence+specif*(1-prevalence))
  }

  
  # compute prop_posit_test and test_costs
  prop_posit_test <- test_costs <- list()
  for(t in test_names) {
    vals <- calc_test_values(t)
    prop_posit_test[[t]] <- vals$prop_posit
    test_costs[[t]] <- vals$test_cost
  }
  
  # print(unlist(prop_posit_test))
  
  # prop offered LTBI treatment
  prop_LTBI_treatm <- lapply(test_names, function(t) {
    return_rate_2nd_app[[t]]*prop_posit_test[[t]]*TPT_uptake
  }) %>% setNames(test_names)
  
  # treatment cost
  LTBI_treatm_cost_eff <- lapply(test_names, function(t) {
    prop_LTBI_treatm[[t]]*TPT_uptake*LTBI_treatm_cost
  }) %>% setNames(test_names)
  
  # QALY scalars
  LTBI_compl_effic_QALY_red <- LTBI_treat_compl*LTBI_treat_effic*(
    1-QALYs$active_TB)*(1+secondary_TB_ratio)
  LTBI_treat_QALY_red <- LTBI_treat_compl*(1-QALYs$TB_treatm)*LTBI_treatm_dur
  LTBI_death_avert <- LTBI_treat_compl*LTBI_treat_effic*(
    1+secondary_TB_ratio)*remaining_life_yrs*CFR_active_TB
  QALY_loss_death_disease <- (1+secondary_TB_ratio)*(
    (1-QALYs$active_TB)+remaining_life_yrs*CFR_active_TB)
  
  # active TB cost saving
  cost_saving_active_TB_avert <- (-LTBI_treat_compl*LTBI_treat_effic*active_TB_treatm_cost*(
    1+secondary_TB_ratio))
  
  # helper function to calculate QALYs per test
  calc_QALY <- function(test_name, term_scalar) {
    prop_LTBI_treatm[[test_name]]*term_scalar*PPV[[test_name]]
  }
  
  QALY_terms <- list(
    active_TB_averted = lapply(test_names, 
      function(t) calc_QALY(t, LTBI_compl_effic_QALY_red)) %>% setNames(test_names),
    TB_deaths_averted = lapply(test_names, 
      function(t) prop_LTBI_treatm[[t]]*PPV[[t]]*LTBI_death_avert) %>% setNames(test_names),
    TB_deaths_QALYloss_nointerv = prevalence*(
      1+secondary_TB_ratio)*remaining_life_yrs*CFR_active_TB,
    QALYloss_treatment = lapply(test_names, 
      function(t) prop_LTBI_treatm[[t]]*LTBI_treat_QALY_red) %>% setNames(test_names),
    QALYloss_false_negats = lapply(test_names, function(t) 
      (1-prop_posit_test[[t]])*(1-NPV[[t]])*QALY_loss_death_disease) %>% setNames(test_names)
  )
  
  # helper to calculate total QALY gain
  calc_total_QALY_gain <- function(x, include_false_neg = FALSE) {
    QALY_terms$active_TB_averted[[x]] + 
      QALY_terms$TB_deaths_averted[[x]]-QALY_terms$QALYloss_treatment[[x]] -
      if (include_false_neg) QALY_terms$QALYloss_false_negats[[x]] else 0
  }
  
  # add up QALY gains
  QALY_terms$QALY_gain_comp_nointerv <- setNames(lapply(test_names, 
    calc_total_QALY_gain), test_names)
  QALY_terms$total_QALY_gain_comp_methods <- setNames(
    lapply(test_names, \(x) calc_total_QALY_gain(x, include_false_neg=T)), test_names)
  
  # all QALY and cost terms
  summ_df <- bind_rows(
    data.frame(do.call(rbind, lapply(QALY_terms, function(x) unlist(x)))) %>% 
      rownames_to_column(var="term"),
    data.frame(term="LTBI_treatm_cost_eff", as.data.frame(t(unlist(LTBI_treatm_cost_eff)))),
    data.frame(term="test_costs", as.data.frame(t(unlist(test_costs))))     ) 
  
  # summary df
  summ_df <- summ_df %>%
    bind_rows(
      summ_df %>%
        filter(term %in% c("LTBI_treatm_cost_eff","test_costs","cost_saving_active_TB_avert")) %>%
        summarise(across(where(is.numeric), sum)) %>%
        mutate(term="total_cost") %>%
        select(term, everything())   )
  
  # print(summ_df)
  list_cea <- list(
    costs_QALYs = summ_df,
    cea_summ = summ_df %>%
      filter(grepl("total|QALY_gain_comp", term)) %>%
      mutate(diff_CTb_IGRA = CTb-IGRA)
  )
  
  # add ratio QALY / total cost
  list_cea$cea_summ <- with(list(df=list_cea$cea_summ), df %>%
    bind_rows(
      tibble( term = "incr_cost_per_QALY",
        IGRA = df %>% filter(term == "total_cost") %>% pull(IGRA) / 
              df %>% filter(term == "QALY_gain_comp_nointerv") %>% pull(IGRA),
        CTb = df %>% filter(term == "total_cost") %>% pull(CTb) / 
              df %>% filter(term == "QALY_gain_comp_nointerv") %>% pull(CTb),
        diff_CTb_IGRA = NA_real_ ) )  ) %>%
    mutate(    across( where(is.numeric), ~ ifelse(term %in% "incr_cost_per_QALY" & .x < 0, NA_real_, .x)
    )
  )
  
  list_cea
})
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# RUN

# # for single param values
# list_cea <- fcn_cea_calc_l_par(list_par = l_par)
# # show value
# list_cea$cea_summ %>% mutate(across(where(is.numeric),~signif(.x,4)))

# function to get vals from list
sample_param <- function(name, value, cv) {
  if (grepl("cost|dur|appointm|yrs|neg|pos", name)) {
    return(rgamma_cv(value, cv))
  } else if (grepl("sensit|specif|rate|uptake|compl|effic|ratio|CFR|QALY", name)) {
    return(rbeta_cv(value, cv))
  } else {
    return(value) # fallback
  }
}

# recursive function
# ---- recursive sampling ----
sample_list <- function(x, cv) {
  if (is.list(x)) {
    out <- mapply(
      function(val, nm) {
        if (is.list(val)) {
          sample_list(val, cv)      # recurse
        } else if (is.numeric(val)) {
          sample_param(nm, val, cv) # sample with name
        } else {
          val
        }
      },
      x, names(x),
      SIMPLIFY = FALSE
    )
    names(out) <- names(x)          # preserve names
    return(out)
  } else if (is.numeric(x)) {
    sample_param("", x, cv)
  } else {
    x
  }
}

}

rm(simple_cea_flag)