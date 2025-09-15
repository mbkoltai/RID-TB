### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# back of the envelope CEA for C-Tb vs IGRA

simple_cea_flag=T
source("functions/cea_functions.R")

# create param list
l_par <- list(
  cost=list(CTb_unitcost=20,
            IGRA_unitcost=25,
            appointm_1st=31.5,
            appointm_2nd=list(
                  neg=list(CTb=19.2,IGRA=0),
                  pos=list(CTb=50.9,IGRA=37.7))),
  test_perf=list(sensit=list(CTb=0.6538,IGRA=0.6538), # assuming same performance as IGRA
                 specif=list(CTb=0.7728,IGRA=0.7728),
                 PPV=list(CTb=0.0395,IGRA=0.0395),
                 NPV=list(CTb=0.997,IGRA=0.997)  ),
  QALYs=list(active_TB=0.72, TB_treatm=0.82),
  CFR_active_TB=0.1,
  remaining_life_yrs=50, # 50
  secondary_TB_ratio=0.2,
  attrit_rate_screening=0.1,
  LTBI_treat_uptake=0.45,
  LTBI_treat_compl=0.75,
  LTBI_treat_effic=0.67,
  LTBI_treatm_dur=1/2,
  LTBI_treatm_cost=200, # 6m treatx ~£400
  active_TB_treatm_cost=1600,
  prevalence=1/100 # 0.92%
)

### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### 
# RUN PSA
list_cea_PSA_summ=list()
for (k_par in 1:500) {

# generate sampled version
list_cea_PSA_summ[[k_par]] <- with(
  list(cv=0.05),
  with(list(l_par_sample=sample_list(l_par, cv)),
       fcn_cea_calc_l_par(l_par_sample)$cea_summ %>%
      mutate(k_it=k_par)   ) )
if (k_par %% 10 ==0) {print(k_par)}

}
rm(k_par)

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# PLOT

with(list(NA), {
  df_plot_single_vals <- list_cea_PSA_summ %>% bind_rows() %>%
  pivot_longer(c(IGRA,CTb,diff_CTb_IGRA),names_to="test") %>% # 
  filter( (term %in% "QALY_gain_comp_nointerv" & !grepl("diff",test)) | 
           (term %in% "total_QALY_gain_comp_methods" & grepl("diff",test)) | 
           (term %in% "total_cost" & !grepl("diff",test)) |
           (term %in% "incr_cost_per_QALY" & !grepl("diff",test))   ) %>%
  mutate(term=case_when(
            grepl("incr_cost",term) ~ "ICER", #  (log10)
            grepl("comp_noint",term) ~ "ΔQALY_no_int",
            grepl("gain_comp",term) ~ "ΔQALY_comp",.default=term) )
  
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
  reframe(metric=case_when(
      # two test values (IGRA and CTb)
      all(c("IGRA","CTb") %in% test) ~ mean(value[test=="CTb"] < value[test=="IGRA"],na.rm=T)*100,
      # only diff_CTb_IGRA
      all(grepl("diff", test)) ~ mean(value > 0,na.rm=T)*100,
      T ~ NA_real_ ),
    max_val=max(value,na.rm=T)) %>%
  mutate(label=paste0("in ", round(metric,1), "% of cases\nCTb < IGRA"),
        label=ifelse(grepl("comp",term),
                str_replace(label,"CTb < IGRA","CTb>IGRA"),label),
        label=ifelse(grepl("QALY_no",term),paste0("in ",round(100-metric,2),
                "% of cases\nCTb > IGRA"),label)  )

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
    aes(x=test, y=mean, label=signif(mean,3)),
    inherit.aes=F,nudge_x=0.18,color="black",size=3,hjust=0) +
  theme_bw() + standard_theme +
  labs(x="",y="",color="Test") +
  theme(legend.position="none",axis.text.x=element_text(angle=0))
  }
)

if (F) {
  ggsave("output/ICER_QALY_QFT_CTb_cost.png", width=33,height=22,units="cm")
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# distribs

list_cea_PSA_summ %>%
  bind_rows() %>%
  pivot_longer(c(IGRA, CTb, diff_CTb_IGRA), names_to="test") %>%
  filter(term == "QALY_gain_comp_nointerv", !is.na(value), !grepl("diff", test)) %>%
ggplot(aes(x=value,fill=test)) +
  geom_histogram(alpha=0.6,bins=30,position="identity",color="black",linewidth=1/5) +
  facet_wrap(~test, scales="free") +
  labs(x="QALY gain (compared to no intervention)",
       y="Count",title="Distribution of QALY gain by test" ) +
  theme_bw() + standard_theme

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# no sampling, just determ calc

# analytical sol
# p_unit_ctb + p_test1 + r_pos*(1-r_attr_scr)*p_test2_pos_ctb + (1-r_pos)*(1-r_attr_scr)*p_test2_neg_ctb=
# p_unit_qft + p_test1 + r_pos*(1-r_attr_scr)*p_test2_pos_qft
# solve for p_unit_ctb:
# p_unit_qft + (1-r_attr_scr)*(r_pos*p_test2_pos_qft-r_pos*p_test2_pos_ctb-(1-r_pos)*p_test2_neg_ctb)
l_out_costs <- lapply(seq(0.1/100,2/100,length.out=20) , \(x_prev) {
  with(with(l_par,list(
    preval=x_prev,          # current prevalence
    p_unit_qft=cost$IGRA_unitcost,
    r_attr_scr=attrit_rate_screening,
    specif=test_perf$specif$CTb,
    sensit=test_perf$sensit$CTb,
    p_test1=cost$appointm_1st,
    p_test2_pos_qft=cost$appointm_2nd$pos$IGRA,
    p_test2_pos_ctb=cost$appointm_2nd$pos$CTb,
    p_test2_neg_ctb=cost$appointm_2nd$neg$CTb) ), {
    # positivity
    r_pos <- preval*sensit+(1-preval)*(1-specif)
    # equivalence price
    p_equiv_unit_price_CTb <- p_unit_qft-(1-r_attr_scr)*(
                r_pos*(p_test2_pos_ctb-p_test2_pos_qft)+(1-r_pos)*p_test2_neg_ctb)
    
    l_out <- list(
      "preval"=x_prev,
      # "p_unit_ctb"=l_tot_cost$p_unit_ctb,
      "equiv_unit_price_CTb"=p_equiv_unit_price_CTb,
      "equiv_total_cost_CTb"=p_equiv_unit_price_CTb + p_test1 + 
                r_pos*(1-r_attr_scr)*p_test2_pos_ctb + (1-r_pos)*(1-r_attr_scr)*p_test2_neg_ctb
      # "total_cost_QFT"=l_tot_cost$total_cost_QFT
      )
    return(l_out)
  })
})

# plot
l_out_costs %>% bind_rows() %>%
  pivot_longer(!preval) %>%
  mutate(name=ifelse(grepl("unit",name),"unit cost of C-Tb","total cost")) %>%
ggplot(aes(x=preval*100,y=value)) + facet_wrap(~name,scale="free_y") +
  geom_line() + labs(x="% prevalence",y="equivalence price (£)") +
  theme_bw() + standard_theme
# save
if (F) {
  ggsave("output/CTb_unitprice_totalcost_equiv_by_preval.png", width=33,height=22,units="cm")
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# Create all combinations: unit cost, treatm uptake, prevalence

param_grid <- with(list(
          # cost_vals=seq(8.5,9.5,length.out=21),
          treat_vals=seq(0.4,0.8,length.out=9),
          prev_vals=seq(0.2/100,2/100,length.out=19) ), {
        expand.grid(
            # CTb_unitcost=cost_vals,
            LTBI_treat_uptake=treat_vals,
            prevalence=prev_vals ) } )
list_cea_PSA_summ <- vector("list",nrow(param_grid))  # or length=number of iterations

for (k_par in 1:length(list_cea_PSA_summ)) {
  # calc
  list_cea_PSA_summ[[k_par]] <- with(list(
    "l_param"=l_par ), {
    
    l_param$prevalence <- param_grid$prevalence[k_par]
    # select par vals
    l_param$cost$CTb_unitcost <- with(l_param, {
    preval=prevalence          # current prevalence
    p_unit_qft=cost$IGRA_unitcost
    r_attr_scr=attrit_rate_screening
    specif=test_perf$specif$CTb
    sensit=test_perf$sensit$CTb
    p_test1=cost$appointm_1st
    p_test2_pos_qft=cost$appointm_2nd$pos$IGRA
    p_test2_pos_ctb=cost$appointm_2nd$pos$CTb
    p_test2_neg_ctb=cost$appointm_2nd$neg$CTb 
    # positivity
    r_pos <- preval*sensit+(1-preval)*(1-specif)
    # equivalence price
    p_equiv_unit_price_CTb <- p_unit_qft-(1-r_attr_scr)*(
                r_pos*(p_test2_pos_ctb-p_test2_pos_qft)+(1-r_pos)*p_test2_neg_ctb)
    } )
    # uptake rate
    l_param$LTBI_treat_uptake <- param_grid$LTBI_treat_uptake[k_par]
    
    # do the calc
    fcn_cea_calc_l_par(list_par=l_param) %>%
      bind_rows() %>% 
      mutate(k_it=k_par,
             unit_price_CTb_equiv=l_param$cost$CTb_unitcost) 
    } )
  
  if (k_par %% 20==0) {print(k_par)}
} 
rm(k_par)

### ### ### ### ### ### ### ### ### ### ### ### 
# PLOT

with(list(df_plot=left_join(
  list_cea_PSA_summ %>% bind_rows(),
  param_grid %>% rownames_to_column(var="k_it") %>% 
        mutate(k_it=as.numeric(k_it)) 
  ) %>%
  filter(term %in% "incr_cost_per_QALY") %>% 
  select(!c(diff_CTb_IGRA)) ), {

  intersection <- left_join(df_plot %>%
      mutate(diff=abs(IGRA-CTb)) %>%
      group_by(prevalence, LTBI_treat_uptake) %>%
      slice_min(diff,n=1,with_ties=F) %>%
      ungroup() %>%
      pivot_longer(c(IGRA, CTb), names_to="test_name", values_to="value") %>%
      filter(!is.na(value)) %>%
      group_by(k_it,prevalence, LTBI_treat_uptake) %>%
      summarise(value=mean(value)),
    df_plot %>% select(k_it,unit_price_CTb_equiv) ) %>%
    mutate(label=paste0(
      "£", round(unit_price_CTb_equiv,2),
      "\nICER=£", round(value/1e3,1), "k" )) %>%
    filter(prevalence<=1.5/100)
  # print(head(intersection))
  
  # affordability frontier
  # assume each tile has width and height determined by the axis steps
  x_step <- diff(sort(unique(intersection$LTBI_treat_uptake)))[1]
  y_step <- diff(sort(unique(intersection$prevalence*100)))[1]
  frontier_edges <- intersection %>% 
    group_by(LTBI_treat_uptake) %>% 
    summarise(prevalence=100*min(prevalence[value<20e3])) %>%
    mutate(x_left=LTBI_treat_uptake - x_step/2,
    x_right=LTBI_treat_uptake + x_step/2,
    y_bottom=prevalence-y_step/2,
    y_top=prevalence+y_step/2 ) %>%
    group_by(prevalence) %>%
    mutate(y_top=if_else(LTBI_treat_uptake > min(LTBI_treat_uptake), y_bottom, y_top) ) %>%
    ungroup()
    # print(frontier_edges)
  
# plot
intersection %>%
  ggplot(aes(x=LTBI_treat_uptake, y=prevalence*100, 
               fill=value/1e3)) +
  geom_tile(color="black") +
  geom_text(aes(label=label), size=4.5) +
  scale_fill_gradient(low="white",high="darkgrey") +
  scale_x_continuous(breaks=unique(intersection$LTBI_treat_uptake),expand=expansion(0.01/2)) +
  scale_y_continuous(breaks = unique(intersection$prevalence)*100,expand=expansion(0.01/2)) + 
  geom_segment(data=frontier_edges, aes(x=x_left, xend=x_right, 
                   y=y_bottom, yend=y_bottom),
               color="red", size=1.2,inherit.aes=F) +
  geom_segment(data=frontier_edges, aes(x=x_left, xend=x_left, 
                   y=y_bottom, yend=y_top),
               color="red", size=1.2,inherit.aes=F) +
  labs(x="TPT uptake", y="% prevalence", fill="ICER (thousand £)",
       title="Heatmap of ICER ~ Prevalence & LTBI Uptake") +
  theme_bw() + standard_theme + theme(legend.position="top")
})

# save
if (F) {
  ggsave("output/ICER_CTb_treatmuptake_preval_heatmap.png", width=33,height=22,units="cm")
}
