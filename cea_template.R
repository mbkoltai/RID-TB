### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# back of the envelope CEA for C-Tb vs IGRA

source("functions/cea_functions.R")

# create param list
l_par <- list(
  cost=list(CTb_unitcost=40,
            IGRA_unitcost=62,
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
list_cea_summ=list()
for (k_par in 1:500) {

# generate sampled version
list_cea_summ[[k_par]] <- with(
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
  df_plot_single_vals <- list_cea_summ %>% bind_rows() %>%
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
        label=ifelse(grepl("comp",term),str_replace(label,"CTb < IGRA","CTb>IGRA"),label),
        label=ifelse(grepl("QALY_no",term),paste0("in ",round(100-metric,2),"% of cases\nCTb > IGRA"),label)  )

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

list_cea_summ %>%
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
# no sampling, just determ calc

# analytical sol
# p_unit_ctb + r_pos*(1-r_attr_scr)*p_test2_pos_ctb + (1-r_pos)*(1-r_attr_scr)*p_test2_neg_ctb = 
# p_unit_qft + r_pos*(1-r_attr_scr)*p_test2_pos_qft
# solve for p_unit_ctb:
# p_unit_qft + (1-r_attr_scr)*(r_pos*p_test2_pos_qft-r_pos*p_test2_pos_ctb-(1-r_pos)*p_test2_neg_ctb)
lapply(seq(0.005,0.02,length.out=10) , \(x_prev) {
  with(list(
    preval=x_prev,          # current prevalence
    p_unit_qft=62,
    r_attr_scr=0.1,
    specif=0.7728,
    sensit=0.6538,
    p_test2_pos_qft = 37.7,
    p_test2_pos_ctb = 50.9,
    p_test2_neg_ctb = 19.2), {
    r_pos <- preval*sensit + (1-preval)*(1-specif)
    p_unit_qft + (1-r_attr_scr)*(r_pos*p_test2_pos_qft-r_pos*p_test2_pos_ctb-(1-r_pos)*p_test2_neg_ctb)
  })
}) %>% unlist()


# Create all combinations
param_grid <-  with(list(
          cost_vals=seq(45,47,length.out=21),
          treat_vals=seq(0.45,0.85,length.out=3),
          prev_vals=seq(0.8/100,1.2/100,length.out=5) ), {
expand.grid(
  CTb_unitcost=cost_vals,
  LTBI_treat_uptake=treat_vals,
  prevalence=prev_vals 
) } )
list_cea_summ <- vector("list",nrow(param_grid))  # or length=number of iterations

for (k_par in 1:nrow(param_grid)) {
  # calc
  list_cea_summ[[k_par]] <- with(list("l_param"=l_par), {
    # select par vals
    l_param$cost$CTb_unitcost <- param_grid$CTb_unitcost[k_par]
    l_param$LTBI_treat_uptake <- param_grid$LTBI_treat_uptake[k_par]
    l_param$prevalence <- param_grid$prevalence[k_par]
    # do the calc
    fcn_cea_calc_l_par(list_par=l_param) %>%
      bind_rows() %>% mutate(k_it=k_par) 
    } )
  
  if (k_par %% 10==0) {print(k_par)}
} 
rm(k_par)

# PLOT
with(list(df_plot=left_join(
  list_cea_summ %>% bind_rows(),
  param_grid %>% rownames_to_column(var="k_it") %>% 
    mutate(k_it=as.numeric(k_it)) ) %>%
  filter(term %in% "incr_cost_per_QALY") %>% 
  select(!c(diff_CTb_IGRA)) ), {

  intersection <- df_plot %>%
    mutate(diff=abs(IGRA-CTb)) %>%
    group_by(prevalence, LTBI_treat_uptake) %>%
    slice_min(diff,n=1,with_ties=F) %>%
    ungroup() %>%
    pivot_longer(c(IGRA, CTb), names_to="test_name", values_to="value") %>%
    filter(!is.na(value)) %>%
    group_by(k_it,CTb_unitcost,prevalence, LTBI_treat_uptake) %>%
    summarise(value=mean(value)) %>%
    mutate(label=paste0(
      "(£", round(CTb_unitcost,1),
      ", ICER=", round(value), ")" ))
  # print(intersection)
  
# plot
df_plot %>%
    pivot_longer(c(IGRA, CTb),names_to="test_name",values_to="value") %>%
  filter(!is.na(value)) %>%
ggplot(aes(x=CTb_unitcost,y=value,group=test_name,color=test_name)) + 
  facet_grid(prevalence~LTBI_treat_uptake,scale="free_y") + 
  # labeller=labeller(prevalence=label_both,LTBI_treat_uptake=label_both
  geom_line() + 
  geom_point(data=intersection,
               aes(x=CTb_unitcost, y=value),
               color="black", size=2, inherit.aes=F) +
  geom_text(data=intersection,aes(x=CTb_unitcost, y=value,label=label),
              vjust=2,hjust=0.5,color="black",inherit.aes=F) +
  scale_y_continuous(expand = expansion(mult=0.5)) +
  ggtitle("ICER trend ~ unit cost: Uptake →, Prevalence ↓") +
  labs(x="C-Tb unit cost",y="ICER",color="") +
  theme_bw() + standard_theme
})

# save
if (F) {
  ggsave("output/ICER_QFT_CTb_unitprice_intersect.png", width=33,height=22,units="cm")
}