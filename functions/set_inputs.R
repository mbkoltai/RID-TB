# --- choose inputs
l_files <- list(
  base_folders = c(
    new = "QFT_fixed_CTb_vary",
    old = "old_model"),
  subfolders = c(
    default     = "uptakeval0.45incr0.01_pricemin6max26incr2",
    qft0.64     = "uptakeval0.64incr0.02_pricemin6max26incr2",
    negret_0.5  = "uptakeval0.45incr0.02_pricemin6max26incr2_negretrate0.5",
    negret_0    = "uptakeval0.45incr0.02_pricemin6max26incr2_negretrate0",
    #
    ctb_high_sensit = "uptakeval0.45incr0.02_pricemin6max26incr2_ctb_high_sensit",
    old_default     = "uptakeval0.45incr0.01_pricemin10max26incr4",
    old_ctb_high_sensit= "uptakeval0.45incr0.02_pricemin10max26incr2_ctb_high_sensit"
  ),
  files = c(
    main  = "all_results_single_incremental_case.csv"
  )
)