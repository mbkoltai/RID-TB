# # --- choose inputs

build_subfolder <- function(uptakeval   = 0.45,
                            incr        = 0.01,
                            pricemin    = 10,
                            pricemax    = 26,
                            priceincr   = 2,
                            negretrate  = NULL,
                            suffix      = NULL) {
  
  s <- sprintf("uptakeval%sincr%s_pricemin%smax%sincr%s",
               uptakeval, incr, pricemin, pricemax, priceincr)
  
  if (!is.null(negretrate)) {
    s <- paste0(s, "_negretrate", negretrate)
  }
  
  if (!is.null(suffix)) {
    s <- paste0(s, "_", suffix)
  }
  
  s
}

set_file_path <- function(base_folder = "QFT_fixed_CTb_vary",
                          file        = "all_results_single_incremental_case.csv",
                          ...) {
  
  subfolder <- build_subfolder(...)
  
  file_path <- file.path("files_for_figs", base_folder, subfolder, file)
  
  if (file.exists(file_path)) {
    message("input exists: ", file_path)
  } else {
    warning("input not found: ", file_path)
  }
  
  list(base_folder = base_folder,
       subfolder   = subfolder,
       file_name   = file,
       file_path   = file_path)
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# l_files <- list(
#   base_folders = c(
#     new = "QFT_fixed_CTb_vary",
#     old = "old_model"),
#   subfolders = c(
#     default = "uptakeval0.45incr0.01_pricemin10max26incr2",
#     # = "uptakeval0.45incr0.01_pricemin6max26incr2",
#     # default0.02increm = "uptakeval0.45incr0.02_pricemin6max26incr2",
#     # default10to26 = "uptakeval0.45incr0.01_pricemin10max26incr2",
#     qft0.64     = "uptakeval0.64incr0.01_pricemin10max26incr2",
#     negret_0.5  = "uptakeval0.45incr0.01_pricemin10max26incr2_negretrate0.5",
#     negret_0    = "uptakeval0.45incr0.02_pricemin6max26incr2_negretrate0",
#     #
#     ctb_high_sensit = "uptakeval0.45incr0.02_pricemin6max26incr2_ctb_high_sensit",
#     old_default     = "uptakeval0.45incr0.01_pricemin10max26incr4",
#     old_ctb_high_sensit= "uptakeval0.45incr0.02_pricemin10max26incr2_ctb_high_sensit"
#   ),
#   files = c(
#     main  = "all_results_single_incremental_case.csv"
#   )
# )