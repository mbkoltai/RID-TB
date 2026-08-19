# ISSUE: incremental (TPT) cost scales with "start" independently, while it shld only
# do that with the start*return product ... looking into this

test_output <- list(
  orig=read_csv(paste0(
  "files_for_figs/QFT_fixed_CTb_vary/",
  "uptakeval0.45incr0.01_pricemin8max24incr2/all_results_single_incremental_case.csv") ),
  modif=read_csv(paste0(
    "../cTB_cea_UK2026/results/uptakeval0.45incr0.01_pricemin6max26incr2/",
    "all_results_single_incremental_case.csv")) )

# PLOT effect of acceptance rate (x-axis) at different uptake levels
local({

uptake_levels <- c(0.45, 0.6, 0.75, 0.85)

bind_rows(
  test_output$orig  |> mutate(version="orig"),
  test_output$modif |> mutate(version="modif")
) |>
  mutate(uptake=start * test_2nd) |>
  # filter(c_ctb == 12,
  #        sapply(uptake, \(u) any(abs(u - uptake_levels) < 1e-4))) |>
  # mutate(`uptake level`=factor(uptake_levels[max.col(-abs(outer(uptake, uptake_levels, `-`)))])) |>
  filter(c_ctb == 12) |>
  mutate(uptake=round(start * test_2nd, 3)) |>
  filter(uptake %in% uptake_levels) |>
  mutate(`uptake level`=factor(uptake)) |>
  select(version, `uptake level`, start, test_2nd,
         `Incremental cost`, `delta cost test`, `delta cost tpt`,
         `Incremental QALY`) |>
  pivot_longer(c(`Incremental cost`, `delta cost test`,
                 `delta cost tpt`, `Incremental QALY`),
               names_to="metric", values_to="value") |>
ggplot(aes(x=start*100, y=value/1e4, colour=version,
          shape=`uptake level`,
          group=interaction(version, `uptake level`))) +
  geom_line() + geom_point(size=2) +
  facet_wrap(~ metric, scales="free_y") +
  labs(x="TPT acceptance %",y="per person value") +
  scale_alpha_manual(values=c(0.35, 0.65, 1)) +
  theme_bw()
})

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###  
# increm. costs and QALYs as a fcn of uptake (x-axis). 
# Acceptance rate (start) as color

bind_rows(
    test_output$orig  |> mutate(version="orig"),
    test_output$modif |> mutate(version="modif") ) |>
    filter(c_ctb == 12) |>
    mutate(uptake=start * test_2nd) |>
    select(version, start, test_2nd, uptake,
           `Incremental cost`, `delta cost test`, `delta cost tpt`,
           `Incremental QALY`) |>
    pivot_longer(c(`Incremental cost`, `delta cost test`,
                   `delta cost tpt`, `Incremental QALY`),
                 names_to="metric", values_to="value") |>
    # filter(round(start * 1000) %% 50 == 0 ) |>
    filter(abs((start/0.05) - round(start/0.05))<1e-5) |>
ggplot(aes(x=uptake * 100, y=value / ifelse(grepl("QALY",metric),1,1e4),
               colour=start*100,
               # alpha=start * 100,
               group=interaction(version, start))) +
    geom_line(alpha=1/2) + # geom_point(size=2) +
    # facet_wrap(~ metric, scales="free_y") +
    facet_grid(version ~ metric, scales="free_y") +
    scale_alpha_continuous(range=c(0.25, 1)) +
    labs(x="Uptake % (start × test_2nd)", y="costs per person, QALY for 10k patients",
         color="TPT acceptance %") +
    theme_bw() + l_plot$standard_theme + theme(legend.position="top") + 
    guides(colour=guide_colourbar(
    barwidth=unit(8, "cm"), barheight=unit(0.4, "cm"),
    title.position="top"))


### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###  
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###  
# linear regression test: how does output depend on c-ctb, start, test_2nd

l_coeffs <- with(list(d=test_output$modif |>
   select(start, test_2nd, c_ctb, inb,
     `Incremental cost`, `Incremental QALY`) ), {

  m_cost <- lm(`Incremental cost` ~ c_ctb + test_2nd + start:test_2nd, data=d)
  m_tpt_cost <- lm(`delta cost tpt` ~ c_ctb + test_2nd + start + start:test_2nd, data=d)
  m_qaly <- lm(`Incremental QALY` ~ start:test_2nd, data=d)
  m_inb  <- lm(`inb` ~ c_ctb + test_2nd + start:test_2nd, data=d)

  d |>
    mutate(
      pred_cost=predict(m_cost),
      pred_qaly=predict(m_qaly),
      resid_cost=`Incremental cost` - pred_cost,
      resid_qaly=`Incremental QALY` - pred_qaly ) |>
    summarise(
      R2_cost=cor(`Incremental cost`, pred_cost)^2,
      R2_qaly=cor(`Incremental QALY`, pred_qaly)^2,
      max_resid_cost=max(abs(resid_cost)),
      max_resid_qaly=max(abs(resid_qaly))
    ) |> print()
  
  return(list(
    coeff_cost=m_cost,
    coeff_qaly=m_qaly,
    coeff_INB=m_inb)) # $coefficients

})

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
## plot result of linear regression

local({
mod_cost <- l_coeffs$coeff_cost

test_output$modif |>
  select(
    start, test_2nd, c_ctb, inb,
    `Incremental cost`, `Incremental QALY` ) |>
  mutate(
    pred_cost=predict(l_coeffs$coeff_cost), # , newdata=pick(everything())
    return_rate=factor(
      round(test_2nd, 2),
      levels=round(seq(0.5, 1, 0.1), 2) ) ) |>
  filter(!is.na(return_rate) & c_ctb %in% c(12,16) & 
      start*test_2nd>=0.45) |>
ggplot(aes(x=start)) +
  facet_grid(c_ctb ~ return_rate,labeller=label_both ) +
  geom_point(aes(y=`Incremental cost`/1e4), alpha=0.6) +
  geom_line(aes(y=pred_cost/1e4), linewidth=1,color="steelblue") +
  # geom_abline(slope=1) +
  labs( x="start", y="Incremental cost (per person)",
    title="Observed vs predicted incremental cost" ) +
  theme_bw()
})

ggsave(filename="output/full_cea_model/checks/uptake_start_effect_cost_QALYs.png",
  width=40, height=26, units="cm")

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# compare NMB and ICERs for different model versions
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
    x_new %>% mutate(src="new"),
    x_old %>% mutate(src="old") )

  both_long <- both %>%
    select(src, c_ctb, start, test_2nd, ICER, inb) %>%
    filter(round(start,3) %in% c(0.45,0.55,0.65,0.75) &
           round(test_2nd,3) %in% c(0.45,0.55,0.65,0.75) & c_ctb >= 8) %>%
    pivot_longer(c(ICER, inb), names_to="metric", values_to="value")

  # View(both_long %>% 
  #     filter(round(c_ctb,3)==10 & 
  #         round(start,3)==0.55 & round(test_2nd,3)==0.55))
  
  mk <- function(m) {
    ggplot(filter(both_long, metric == m),
           aes(c_ctb, value/1e3, colour=src)) +
      geom_point(alpha=.6,size=2) +
      geom_line(aes(group=src), alpha=.4) +
      facet_grid(start ~ test_2nd, labeller=label_both) +
      labs(title=m, y=paste0(m, " (/1e3)")) +
      theme_bw()
  }
  
  library(patchwork)
  p <- mk("ICER") / mk("inb")   # or just print(mk("ICER")) and print(mk("inb"))
  print(p)

})

