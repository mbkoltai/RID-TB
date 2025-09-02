### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# back of the envelope CEA for C-Tb vs TST

l_par <- list(
  cost=list(CTb_unitcost=10,
            TST_unitcost=10,
            appointm_1st=31.5,
            appointm_2nd_neg=19.2,
            appointm_2nd_pos=50.9),
  test_perf=list(sensit=list(CTb=0.728,TST5=0.8077),
                 specif=list(CTb=0.8351,TST5=0.5584),
                 PPV=list(CTb=0.0395,TST5=0.0168),
                 NPV=list(CTb=0.997,TST5=0.9968)  ),
  QALYs=list(active_TB=0.72, TB_treatm=0.82),
  CFR_active_TB=0.1,
  remaining_life_yrs=40,
  secondary_TB_ratio=0.2,
  attrit_rate=0.1,
  LTBI_treat_uptake=0.45,
  LTBI_treat_compl=0.75,
  LTBI_treat_effic=0.67,
  LTBI_treatm_dur=1/2,
  LTBI_treatm_cost=400, # 6m treatx ~£400
  prevalence=0.92/100 # 0.92%
)

# output
list_cea <- with(l_par,{
  prop_posit_test <- list(
                "TST"=prevalence*test_perf$sensit$TST5 + (1-prevalence)*(1-test_perf$specif$TST5),
                "CTb"=prevalence*test_perf$sensit$CTb + (1-prevalence)*(1-test_perf$specif$CTb) )
  # costs
  test_costs <- list("TST"=cost$TST_unitcost + cost$appointm_1st+
                         (1-attrit_rate)*( prop_posit_test$TST*cost$appointm_2nd_pos + 
                                          (1-prop_posit_test$TST)*cost$appointm_2nd_neg ),
                    "CTb"=cost$CTb_unitcost + cost$appointm_1st+
                         (1-attrit_rate)*( prop_posit_test$CTb*cost$appointm_2nd_pos + 
                                          (1-prop_posit_test$CTb)*cost$appointm_2nd_neg ) )
  # prop offered LTBI treatment
  prop_LTBI_treatm <- list("TST"=(1-attrit_rate)*prop_posit_test$TST*LTBI_treat_uptake,
                           "CTb"=(1-attrit_rate)*prop_posit_test$CTb*LTBI_treat_uptake)  
  # treatment cost
  treatm_cost <- list("TST"=prop_LTBI_treatm$TST*LTBI_treat_uptake*LTBI_treatm_cost,
                      "CTb"=prop_LTBI_treatm$CTb*LTBI_treat_uptake*LTBI_treatm_cost)
  #  QALY red averted by completed LTBI treatm
  LTBI_compl_effic_QALY_red <- LTBI_treat_compl*LTBI_treat_effic*(1-QALYs$active_TB)*(1+secondary_TB_ratio)
  # QALY red by LTBI treatment
  LTBI_treat_QALY_red <- LTBI_treat_compl*(1-QALYs$TB_treatm)*LTBI_treatm_dur
  # deaths averted
  LTBI_death_avert <- LTBI_treat_compl*LTBI_treat_effic*(1+secondary_TB_ratio)*remaining_life_yrs*CFR_active_TB
  # QALY loss of deaths and disease
  QALY_loss_death_disease <- (1+secondary_TB_ratio)*((1-QALYs$active_TB)+remaining_life_yrs*CFR_active_TB)
  
  # QALYs
  QALY_terms <- list(
    "active_TB_averted"=list(
      "TST"=prop_LTBI_treatm$TST*LTBI_compl_effic_QALY_red*test_perf$PPV$TST,
      "CTb"=prop_LTBI_treatm$CTb*LTBI_compl_effic_QALY_red*test_perf$PPV$CTb ),
    "TB_deaths_averted"=list(
      "TST"=prop_LTBI_treatm$TST*test_perf$PPV$TST*LTBI_death_avert,
      "CTb"=prop_LTBI_treatm$CTb*test_perf$PPV$CTb*LTBI_death_avert ),
    "TB_deaths_QALYloss_nointerv"=prevalence*(1+secondary_TB_ratio)*remaining_life_yrs*CFR_active_TB,
    "QALYloss_treatment"=list(
      "TST"=prop_LTBI_treatm$TST*LTBI_treat_QALY_red,
      "CTb"=prop_LTBI_treatm$CTb*LTBI_treat_QALY_red ),
    "QALYloss_false_negats"=list(
      "TST"=(1-prop_posit_test$TST)*(1-test_perf$NPV$TST5)*QALY_loss_death_disease,
      "CTb"=(1-prop_posit_test$CTb)*(1-test_perf$NPV$CTb)*QALY_loss_death_disease )
    )
  # add up
  # compared to no intervention
  QALY_terms$QALY_gain_comp_nointerv <- setNames(nm = names(test_costs),
  lapply(names(test_costs), \(x) { with(QALY_terms, 
          active_TB_averted[[x]]+TB_deaths_averted[[x]]-QALYloss_treatment[[x]] )  })  )
  # for comparison across 2 methods
  QALY_terms$total_QALY_gain_comp_methods <- setNames(nm = names(test_costs),
  lapply(names(test_costs), \(x) { with(QALY_terms,
          active_TB_averted[[x]]+TB_deaths_averted[[x]]-(
           QALYloss_treatment[[x]]+QALYloss_false_negats[[x]]))  })  )
    
  # all QALY and cost terms
  summ_df <- bind_rows(
     data.frame( do.call(rbind, lapply(QALY_terms, function(x) unlist(x))) ) %>% 
              rownames_to_column(var="term"),
     data.frame(term="treatm_cost",as.data.frame(t(unlist(treatm_cost)))),
     data.frame(term="test_costs",as.data.frame(t(unlist(test_costs)))) )
    
  list(costs_QALYs=summ_df,
    cea_summ=summ_df %>%
  bind_rows(
    summ_df %>%
      filter(term %in% c("treatm_cost", "test_costs")) %>%  # select only cost rows
      summarise(across(where(is.numeric), sum)) %>%        # sum numeric columns
      mutate(term = "total_cost") %>%                      # label the row
      select(term, everything()) ) %>%
  filter(grepl("total",term) ) %>%
  mutate(diff=CTb-TST))
  
})
