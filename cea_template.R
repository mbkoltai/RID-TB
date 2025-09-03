### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# back of the envelope CEA for C-Tb vs TST

l_par <- list(
  cost=list(CTb_unitcost=10,
            TST_unitcost=10,
            appointm_1st=31.5,
            appointm_2nd_neg=19.2,
            appointm_2nd_pos=50.9),
  test_perf=list(sensit=list(CTb=0.728,TST=0.8077), # TST is TST5mm
                 specif=list(CTb=0.8351,TST=0.5584),
                 PPV=list(CTb=0.0395,TST=0.0168),
                 NPV=list(CTb=0.997,TST=0.9968)  ),
  QALYs=list(active_TB=0.72, TB_treatm=0.82),
  CFR_active_TB=0.1,
  remaining_life_yrs=50,
  secondary_TB_ratio=0.2,
  attrit_rate=0.1,
  LTBI_treat_uptake=0.45,
  LTBI_treat_compl=0.75,
  LTBI_treat_effic=0.67,
  LTBI_treatm_dur=1/2,
  LTBI_treatm_cost=200, # 6m treatx ~£400
  active_TB_treatm_cost=1600,
  prevalence=2/100 # 0.92%
)

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# function to calculate CEA

fcn_cea_calc_l_par <- function(list_par) {
  with(list_par, {
  test_names <- c("TST", "CTb")
  # helper function to calculate proportion positive and test costs
  calc_test_values <- function(test_name) {
    prop_posit <- prevalence*test_perf$sensit[[test_name]] + 
                  (1-prevalence)*(1-test_perf$specif[[test_name]])
    test_cost <- cost[[paste0(test_name, "_unitcost")]] + cost$appointm_1st +
                 (1-attrit_rate)*(prop_posit*cost$appointm_2nd_pos + 
                                      (1-prop_posit)*cost$appointm_2nd_neg)
    list(prop_posit = prop_posit, test_cost = test_cost)
  }
  
  # compute prop_posit_test and test_costs
  prop_posit_test <- test_costs <- list()
  for(t in test_names) {
    vals <- calc_test_values(t)
    prop_posit_test[[t]] <- vals$prop_posit
    test_costs[[t]] <- vals$test_cost
  }
  
  # prop offered LTBI treatment
  prop_LTBI_treatm <- lapply(test_names, function(t) {
    (1-attrit_rate)*prop_posit_test[[t]]*LTBI_treat_uptake
  }) %>% setNames(test_names)
  
  # treatment cost
  LTBI_treatm_cost_eff <- lapply(test_names, function(t) {
    prop_LTBI_treatm[[t]]*LTBI_treat_uptake*LTBI_treatm_cost
  }) %>% setNames(test_names)
  
  # QALY scalars
  LTBI_compl_effic_QALY_red <- LTBI_treat_compl*LTBI_treat_effic*(1-QALYs$active_TB)*(1+secondary_TB_ratio)
  LTBI_treat_QALY_red <- LTBI_treat_compl*(1-QALYs$TB_treatm)*LTBI_treatm_dur
  LTBI_death_avert <- LTBI_treat_compl*LTBI_treat_effic*(1 + secondary_TB_ratio)*remaining_life_yrs*CFR_active_TB
  QALY_loss_death_disease <- (1 + secondary_TB_ratio)*((1-QALYs$active_TB)+remaining_life_yrs*CFR_active_TB)
  
  # active TB cost saving
  cost_saving_active_TB_avert <- (-LTBI_treat_compl*LTBI_treat_effic*active_TB_treatm_cost*(1+secondary_TB_ratio))
  
  # helper function to calculate QALYs per test
  calc_QALY <- function(test_name, term_scalar) {
    prop_LTBI_treatm[[test_name]]*term_scalar*test_perf$PPV[[test_name]]
  }
  
  QALY_terms <- list(
    active_TB_averted = lapply(test_names, 
      function(t) calc_QALY(t, LTBI_compl_effic_QALY_red)) %>% setNames(test_names),
    TB_deaths_averted = lapply(test_names, 
      function(t) prop_LTBI_treatm[[t]]*test_perf$PPV[[t]]*LTBI_death_avert) %>% setNames(test_names),
    TB_deaths_QALYloss_nointerv = prevalence*(1 + secondary_TB_ratio)*remaining_life_yrs*CFR_active_TB,
    QALYloss_treatment = lapply(test_names, 
      function(t) prop_LTBI_treatm[[t]]*LTBI_treat_QALY_red) %>% setNames(test_names),
    QALYloss_false_negats = lapply(test_names, function(t) 
      (1-prop_posit_test[[t]])*(1-test_perf$NPV[[t]])*QALY_loss_death_disease) %>% setNames(test_names)
  )
  
  # helper to calculate total QALY gain
  calc_total_QALY_gain <- function(x, include_false_neg = FALSE) {
    QALY_terms$active_TB_averted[[x]] + QALY_terms$TB_deaths_averted[[x]]-QALY_terms$QALYloss_treatment[[x]] -
      if (include_false_neg) QALY_terms$QALYloss_false_negats[[x]] else 0
  }
  
  # add up QALY gains
  QALY_terms$QALY_gain_comp_nointerv <- setNames(lapply(test_names, calc_total_QALY_gain), test_names)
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
      mutate(diff_CTb_TST = CTb-TST)
  )
  
  # add ratio QALY / total cost
  list_cea$cea_summ <- with(list(df=list_cea$cea_summ), df %>%
    bind_rows(
      tibble( term = "incr_cost_per_QALY",
        TST = df %>% filter(term == "total_cost") %>% pull(TST) / 
              df %>% filter(term == "QALY_gain_comp_nointerv") %>% pull(TST),
        CTb = df %>% filter(term == "total_cost") %>% pull(CTb) / 
              df %>% filter(term == "QALY_gain_comp_nointerv") %>% pull(CTb),
        diff_CTb_TST = NA_real_ ) )  ) %>%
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

# PSA

list_cea_summ=list()
for (k_par in 1:1e3) {

list_cea_summ[[k_par]] <- with(
  list(l_par_sample=with(list(cv=0.05),
list(
  cost = lapply(
    c(CTb_unitcost=10, TST_unitcost=10, appointm_1st=31.5,
      appointm_2nd_neg=19.2, appointm_2nd_pos=50.9),
    \(m) rgamma_cv(m, cv) ),
  
  test_perf = list(
    sensit = lapply(c(CTb=0.728, TST=0.8077), \(m) rbeta_cv(m, cv)),
    specif = lapply(c(CTb=0.8351, TST=0.5584), \(m) rbeta_cv(m, cv)),
    PPV = lapply(c(CTb=0.0395, TST=0.0168), \(m) rbeta_cv(m, cv/10)),
    NPV = lapply(c(CTb=0.997, TST=0.9968), \(m) rbeta_cv(m, cv/10)) ),
  
  QALYs = lapply(c(active_TB=0.72, TB_treatm=0.82), \(m) rbeta_cv(m, cv)),
  
  CFR_active_TB=rbeta_cv(0.1, cv),
  remaining_life_yrs=rgamma_cv(40, cv),
  secondary_TB_ratio=rbeta_cv(0.2, cv),
  attrit_rate=rbeta_cv(0.1, cv),
  LTBI_treat_uptake=rbeta_cv(0.45, cv),
  LTBI_treat_compl=rbeta_cv(0.75, cv),
  LTBI_treat_effic=rbeta_cv(0.67, cv),
  LTBI_treatm_dur=rgamma_cv(0.5, cv),
  LTBI_treatm_cost=rgamma_cv(400, cv),
  active_TB_treatm_cost=1700,
  prevalence=rbeta_cv(0.02, cv) ) ) ), 
  # calc CEA
  fcn_cea_calc_l_par(l_par_sample)      )$cea_summ %>%
  mutate(k_it=k_par)
  
if (k_par %% 10 ==0) {print(k_par)}

}
rm(k_par)

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# PLOT

with(list(NA), {
  df_plot_single_vals <- list_cea_summ %>% bind_rows() %>%
  pivot_longer(c(TST,CTb,diff_CTb_TST),names_to="test") %>% # 
  filter( (term %in% "QALY_gain_comp_nointerv" & !grepl("diff",test)) | 
           (term %in% "total_QALY_gain_comp_methods" & grepl("diff",test)) | 
           (term %in% "total_cost" & !grepl("diff",test)) |
           (term %in% "incr_cost_per_QALY" & !grepl("diff",test))   ) %>%
  mutate(term=case_when(
            grepl("incr_cost",term) ~ "ICER (log10)",
            grepl("comp_noint",term) ~ "ΔQALY_no_int",
            grepl("gain_comp",term) ~ "ΔQALY_comp",.default = term),
        value=ifelse(grepl("ICER",term),log10(value),value)  )
  
summary_df <- df_plot_single_vals %>%
  group_by(term, test) %>%
  summarise(
    mean=mean(value,na.rm=T),
    CI95_low=quantile(value, 0.025, na.rm=T),
    CI95_high=quantile(value, 0.975, na.rm=T),
    CI50_low=quantile(value, 0.25, na.rm=T),
    CI50_high=quantile(value, 0.75, na.rm=T),
    .groups="drop")
# print(summary_df)
df_pairwise_comp <- df_plot_single_vals %>%
  group_by(term) %>%
  reframe(metric = case_when(
      # two test values (TST and CTb)
      all(c("TST","CTb") %in% test) ~ mean(value[test=="CTb"] < value[test=="TST"],na.rm=T)*100,
      # only diff_CTb_TST
      all(grepl("diff", test)) ~ mean(value > 0,na.rm=T)*100,
      T ~ NA_real_ ),
    max_val=max(value,na.rm=T)) %>%
  mutate(label=paste0("in ", round(metric,1), "% of cases\nCTb < TST"),
        label=ifelse(grepl("comp",term),str_replace(label,"CTb < TST","CTb>TST"),label),
        label=ifelse(grepl("QALY_no",term),paste0("in ",round(100-metric,2),"% of cases\nCTb > TST"),label)  )

df_plot_single_vals %>%
ggplot(aes(x=test, y=value, color=test)) +
  facet_wrap(~term,scales="free",ncol=4) +
  geom_jitter(width=0.15, alpha=0.3, size=1) +  # semi-transparent sampling points
  geom_boxplot(data=summary_df, aes(x=test, middle=mean,
              lower=CI50_low, upper=CI50_high,
              ymin=CI95_low,ymax=CI95_high),fill=NA,
              stat="identity", width=0.3,show.legend=F, inherit.aes=F) +
  geom_text(data=df_pairwise_comp,
        aes(x=5/6, y=0.9*max_val, label=label),
        inherit.aes=F,color="black", size=3,hjust=0.5) +
  geom_text(data=summary_df, #  %>% mutate(mean=),
    aes(x=test, y=mean, label=signif(ifelse(grepl("ICER",term),10^mean,mean),3)),
    inherit.aes=F,nudge_x=0.18,color="black",size=3,hjust=0) +
  theme_bw() + standard_theme +
  labs(x="",y="",color="Test") +
  theme(legend.position="none",axis.text.x=element_text(angle=0))
  }
)

if (F) {
  ggsave("output/ICER_QALY_cost.png", width=33,height=22,units="cm")
  }