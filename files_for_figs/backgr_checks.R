# library(patchwork)  # only for stacking the two; optional

local({

  x_old <- read_csv(
    # "files_for_figs/QFT_fixed_CTb_vary/all_results_single_incremental_case_qft64.csv"
    # "files_for_figs/QFT_fixed_CTb_vary/all_results_single_incremental_case.csv"
    "files_for_figs/QFT_CTb_covary/all_results_single_incremental_case_vary.csv"
    )
  x_new <- read_csv(
    "files_for_figs/Re_cTB/all_results_single_incremental_case_vary.csv"
    # "files_for_figs/Re_cTB/all_results_single_incremental_case_qft64.csv"
    )

  both <- bind_rows(
    x_new %>% mutate(src = "new"),
    x_old %>% mutate(src = "old") )

  both_long <- both %>%
    select(src, c_ctb, start, test_2nd, ICER, inb) %>%
    filter(round(start,3) %in% c(0.45,0.55,0.65,0.75) &
           round(test_2nd,3) %in% c(0.45,0.55,0.65,0.75) & c_ctb >= 8) %>%
    pivot_longer(c(ICER, inb), names_to = "metric", values_to = "value")

  View(both_long %>% 
      filter(round(c_ctb,3)==10 & round(start,3)==0.55 & round(test_2nd,3)==0.55))
  
  mk <- function(m) {
    ggplot(filter(both_long, metric == m),
           aes(c_ctb, value/1e3, colour = src)) +
      geom_point(alpha = .6,size=2) +
      geom_line(aes(group = src), alpha = .4) +
      facet_grid(start ~ test_2nd, labeller = label_both) +
      labs(title = m, y = paste0(m, " (/1e3)")) +
      theme_bw()
  }

  mk("ICER") / mk("inb")   # or just print(mk("ICER")) and print(mk("inb"))
})