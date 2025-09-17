### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# back of the envelope CEA for C-Tb vs IGRA

simple_cea_flag=T
source("functions/cea_functions.R")

# create param list
l_par <- list(
  cost=list(CTb_unitcost=9,
            IGRA_unitcost=25,
            appointm_1st=31.5,
            appointm_2nd=list(
                  neg=list(CTb=19.2,IGRA=0),
                  pos=list(CTb=50.9,IGRA=37.7))),
  test_perf=list(sensit=list(CTb=0.6538,IGRA=0.6538), # assuming same performance as IGRA
                 specif=list(CTb=0.7728,IGRA=0.7728),
                 PPV=list(CTb=0.0395,IGRA=0.0395),
                 NPV=list(CTb=0.997,IGRA=0.997)  ),
  # return rate for 2nd appment (means bit diff things for CTb and IGRA)
  return_rate_2nd_app=list(CTb=0.9,IGRA=0.9),
  QALYs=list(active_TB=0.72, TB_treatm=0.82),
  CFR_active_TB=0.1,
  remaining_life_yrs=50, # 50
  secondary_TB_ratio=0.2,
  TPT_uptake=0.5,
  LTBI_treat_compl=0.7,
  LTBI_treat_effic=0.7,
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
  theme_bw() + l_plot$standard_theme +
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
  theme_bw() + l_plot$standard_theme

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# no sampling, just determ calc

# analytical sol
# p_unit_ctb + p_test1 + r_pos*(1-r_attr_scr)*p_test2_pos_ctb + (1-r_pos)*(1-r_attr_scr)*p_test2_neg_ctb=
# p_unit_qft + p_test1 + r_pos*(1-r_attr_scr)*p_test2_pos_qft
# solve for p_unit_ctb:
# p_unit_qft + (1-r_attr_scr)*(r_pos*p_test2_pos_qft-r_pos*p_test2_pos_ctb-(1-r_pos)*p_test2_neg_ctb)
# if ATTRITION RATE is the same!
l_out_costs <- lapply(seq(0.1/100,2/100,length.out=20) , \(x_prev) {
  with(with(l_par,list(
    preval=x_prev,          # current prevalence
    p_unit_qft=cost$IGRA_unitcost,
    # assuming return rate for 2nd app same
    r_return=l_par$return_rate_2nd_app$CTb,
    # r_return_IGRA=l_par$return_rate_2nd_app$IGRA,
    specif=test_perf$specif$CTb,
    sensit=test_perf$sensit$CTb,
    p_test1=cost$appointm_1st,
    p_test2_pos_qft=cost$appointm_2nd$pos$IGRA,
    p_test2_pos_ctb=cost$appointm_2nd$pos$CTb,
    p_test2_neg_ctb=cost$appointm_2nd$neg$CTb) ), {
    # positivity
    r_pos <- preval*sensit+(1-preval)*(1-specif)
    # equivalence price
    p_equiv_unit_price_CTb <- p_unit_qft-r_return*(
                r_pos*(p_test2_pos_ctb-p_test2_pos_qft)+(1-r_pos)*p_test2_neg_ctb)
    
    l_out <- list(
      "preval"=x_prev,
      # "p_unit_ctb"=l_tot_cost$p_unit_ctb,
      "equiv_unit_price_CTb"=p_equiv_unit_price_CTb,
      "equiv_total_cost_CTb"=p_equiv_unit_price_CTb + p_test1 + 
                r_pos*r_return*p_test2_pos_ctb + (1-r_pos)*r_return*p_test2_neg_ctb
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
  theme_bw() + l_plot$standard_theme
# save
if (F) {
  ggsave("output/CTb_unitprice_totalcost_equiv_by_preval.png", width=33,height=22,units="cm")
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# scan in:
# unit price, 2nd appointm return for CTb (fixed for IGRA at 90%)
# 

list_cea_parscan <- with(list(
  "param_grid"=expand.grid(
        return_rate_CTb_2nd=seq(0.8,1,length.out=5),
        prevalence=seq(0.88/100,0.96/100,length.out=5),
        TPT_uptake=seq(0.6,1,length.out=5),
        CTb_unit_price=seq.default(2,16,2))
           ), {

list_cea_parscan <- vector("list",nrow(param_grid))  # or length=number of iterations

for (k_par in 1:length(list_cea_parscan)) { # 
  # calc
  list_cea_parscan[[k_par]] <- with(list(
    "l_param"=l_par ), {
      
      l_param$return_rate_2nd_app$CTb <- param_grid$return_rate_CTb_2nd[k_par]
      l_param$prevalence <- param_grid$prevalence[k_par]
      # unit price of CTb 
      l_param$cost$CTb_unitcost <- param_grid$CTb_unit_price[k_par]
      l_param$TPT_uptake <- param_grid$TPT_uptake[k_par]
      
      # CEA calc
      fcn_cea_calc_l_par(list_par=l_param) %>%
        bind_rows() %>% 
        mutate(k_it=k_par) 
    } )
  
  if (k_par %% 20==0) {print(paste0(k_par,"/",length(list_cea_parscan)))}
} 

list_cea_parscan <- left_join(
  list_cea_parscan %>% bind_rows(),
  param_grid %>% rownames_to_column(var="k_it") %>% 
    mutate(k_it=as.numeric(k_it))  
) %>% # select(!diff_CTb_IGRA) %>%
  relocate(k_it,.before=term) %>% 
  relocate(c(IGRA,CTb),.after=last_col()) 

return(list_cea_parscan)
  }
)

### ### ### ### ### ### ### ### ### 
# PLOT

with(list(df_plot=list_cea_parscan %>% 
  filter(term %in% "incr_cost_per_QALY") %>%
  # pivot_longer(c(IGRA,CTb),names_to="test_type",values_to="ICER")
  mutate(increm_ICER=CTb-IGRA,
         return_rate_CTb_2nd=return_rate_CTb_2nd*100,
         prevalence=prevalence*100,
         TPT_uptake=TPT_uptake*100 ) ), {
  
    df_plot_processed <- df_plot %>%
    mutate(CTb_range=case_when(
               CTb < 2e4 ~ "< £20k",
               CTb >= 2e4 & CTb < 3e4 ~ "£20–30k",
               T ~ NA_character_ ),
          prev_str=paste0("prev. ",prevalence,"%"),
          TPT_uptake_str=paste0("TPT ",TPT_uptake,"%"),
          TPT_uptake_str=factor(TPT_uptake_str,levels=unique(TPT_uptake_str))  )  

    caption_str <- with(l_par, paste0("TPT completion: ",100*LTBI_treat_compl,
      "%, TPT efficacy: ",100*LTBI_treat_effic,
      "%\nTPT cost: £", LTBI_treatm_cost,
       ", active TB treatx cost: £",active_TB_treatm_cost) )
df_plot_processed %>%
ggplot(aes(x=CTb_unit_price, y=return_rate_CTb_2nd, fill=increm_ICER/1e3)) + 
  facet_grid(prev_str~TPT_uptake_str) + 
  geom_tile(color="black") +
  scale_fill_gradient2(low="blue",mid="white",high="red",midpoint=0,
                       breaks=pretty(df_plot$increm_ICER / 1e3, n=7)) +
  # display ICER if lower for CTb
  geom_text(data=~subset(.,increm_ICER<0),aes(label=round(CTb/1e3,1)),color="blue",size=2.8) +
  # green frame if cost effective
  geom_tile(data=~subset(.,!is.na(CTb_range)),aes(color=CTb_range), linewidth=2/3, fill=NA) +
  scale_color_manual(values=c("< £20k"="green","£20–30k"="darkgreen"),name="CTb ICER") +
  labs(x="CTb unit price", 
       y="% return to 2nd appointment (90% for IGRA)", fill="ΔICER (£k)",
       title="→ accept TPT % | ↓ prevalence % ", caption = caption_str) +
  scale_x_continuous(breaks=unique(list_cea_parscan$CTb_unit_price),expand=expansion(0.01/2)) +
  scale_y_continuous(expand=expansion(0.01/2)) +
  theme_bw() + l_plot$standard_theme + 
  theme(legend.box.background=element_rect(color="black",fill=NA),
        legend.text=element_text(size=13), 
        strip.text=element_text(size=18)) + # legend.position="top",
  guides(fill=guide_colorbar(barwidth=2,barheight=10))
         }
)

# save
if (F) {
  ggsave("output/ICER_heatmap_unitprice_TPTacc_preval_returnrate.png",
    width=38,height=26,units="cm")
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# plot just one panel

with(list(df_plot=list_cea_parscan %>% 
  filter(term %in% "incr_cost_per_QALY") %>%
  # pivot_longer(c(IGRA,CTb),names_to="test_type",values_to="ICER")
  mutate(increm_ICER=CTb-IGRA,
         return_rate_CTb_2nd=return_rate_CTb_2nd*100,
         prevalence=prevalence*100,
         TPT_uptake=TPT_uptake*100 ) ), {
  
    df_plot_processed <- df_plot %>%
    mutate(CTb_range=case_when(
               CTb < 2e4 ~ "<£20k",
               CTb >= 2e4 & CTb < 3e4 ~ "£20–30k",
               T ~ NA_character_ ),
          prev_str=paste0("prev. ",prevalence,"%"),
          TPT_uptake_str=paste0("TPT ",TPT_uptake,"%"),
          TPT_uptake_str=factor(TPT_uptake_str,levels=unique(TPT_uptake_str))  ) %>%
      filter(near(prevalence, 0.92) & near(TPT_uptake,80) )
    # print(df_plot_processed)
    
    caption_str <- with(l_par, paste0("TPT completion: ",100*LTBI_treat_compl,
      "%, TPT efficacy: ",100*LTBI_treat_effic,
      "%\nTPT cost: £", LTBI_treatm_cost,
       ", active TB treatx cost: £",active_TB_treatm_cost) )
df_plot_processed %>%
ggplot(aes(x=CTb_unit_price, y=return_rate_CTb_2nd, fill=increm_ICER/1e3)) + 
  geom_tile(color="black") +
  scale_fill_gradient2(low="blue",mid="white",high="red",midpoint=0,
                       breaks=pretty(df_plot$increm_ICER/1e3,n=7)) +
  # display ICER if lower for CTb
  geom_text(data=~subset(.,increm_ICER<0),
    aes(label=paste0("£",round(CTb/1e3,1),"k") ),color="blue",size=7) +
  # green frame if cost effective
  geom_tile(data=~subset(.,!is.na(CTb_range)),aes(color=CTb_range), linewidth=1, fill=NA) +
  scale_color_manual(values=c("< £20k"="green","£20–30k"="darkgreen"),name="CTb ICER") +
  labs(x="CTb unit price", 
       y="% return to 2nd appointment (90% for IGRA)", fill="ΔICER (£k)",
       title="incremental ICER at prevalence=0.92%, TPT uptake 80%", caption=caption_str) +
  scale_x_continuous(breaks=unique(list_cea_parscan$CTb_unit_price),expand=expansion(0.01/2)) +
  scale_y_continuous(expand=expansion(0.01/2)) +
  theme_bw() + l_plot$standard_theme + 
  theme(legend.box.background=element_rect(color="black",fill=NA),
        legend.text=element_text(size=13), plot.caption=element_text(size=14),
        strip.text=element_text(size=18)) + # legend.position="top",
  guides(fill=guide_colorbar(barwidth=2,barheight=10))
         }
)

# save
if (F) {
  ggsave("output/ICER_heatmap_unitprice_TPTacc_sel.png",
    width=38,height=26,units="cm")
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# Create permutations along dims: (return rate) x prevalence
# and calculate EQUIV PRICE at each sampling point

param_grid <- with(list(
          # cost_vals=seq(8.5,9.5,length.out=21),
          r_return_vals=seq(0.7,1,length.out=7),
          prev_vals=seq(0.8/100,1.2/100,length.out=17) ), {
        expand.grid(
            return_rate_CTb_2nd=r_return_vals,
            prevalence=prev_vals ) } )
list_cea_parscan <- vector("list",nrow(param_grid))  # or length=number of iterations

for (k_par in 1:length(list_cea_parscan)) {
  # calc
  list_cea_parscan[[k_par]] <- with(list(
    "l_param"=l_par ), {
    
      l_param$return_rate_2nd_app$CTb <- param_grid$return_rate_CTb_2nd[k_par]
      l_param$prevalence <- param_grid$prevalence[k_par]
    # calculate unit price of CTb where it's the same as QFT
    l_param$cost$CTb_unitcost <- with(l_par, {
      preval=param_grid$prevalence[k_par] # current prevalence
      r_return_ctb=param_grid$return_rate_CTb_2nd[k_par]
      p_unit_qft=cost$IGRA_unitcost
      specif=test_perf$specif$CTb
      sensit=test_perf$sensit$CTb
      p_test1=cost$appointm_1st
      p_test2_pos_qft=cost$appointm_2nd$pos$IGRA
      p_test2_pos_ctb=cost$appointm_2nd$pos$CTb
      p_test2_neg_ctb=cost$appointm_2nd$neg$CTb 
      total_treatm_cost=TPT_uptake*LTBI_treatm_cost*LTBI_treat_compl
      # positivity
      r_pos <- preval*sensit+(1-preval)*(1-specif)
      # equivalence price
      p_equiv_unit_price_CTb <- p_unit_qft - (
        r_pos*( r_return_ctb*(p_test2_pos_ctb+total_treatm_cost) - 
                  return_rate_2nd_app$IGRA*(p_test2_pos_qft+total_treatm_cost) ) + 
          (1-r_pos)*r_return_ctb*p_test2_neg_ctb )
      return(p_equiv_unit_price_CTb)
    } )
    # print(l_param$cost$CTb_unitcost)

    # CEA calc
    fcn_cea_calc_l_par(list_par=l_param) %>%
      bind_rows() %>% 
      mutate(k_it=k_par,
             unit_price_CTb_equiv=l_param$cost$CTb_unitcost) 
    } )
  
  if (k_par %% 20==0) {print(paste0(k_par,"/",length(list_cea_parscan)))}
} 
rm(k_par)

### ### ### ### ### ### ### ### ### ### ### ### 
# PLOT

with(list(df_plot=left_join(
  list_cea_parscan %>% bind_rows(),
  param_grid %>% rownames_to_column(var="k_it") %>% 
        mutate(k_it=as.numeric(k_it)) 
  ) %>%
  filter(term %in% "incr_cost_per_QALY") %>% 
  select(!c(diff_CTb_IGRA))
  ), {

  intersection <- df_plot %>%
    mutate(increm_ICER=CTb-IGRA,
           return_rate_CTb_2nd=100*return_rate_CTb_2nd,
           prevalence=100*prevalence,
           label=paste0("unit price: ", round(unit_price_CTb_equiv,2),
                        "\nICERs=(",signif(CTb/1e3,3),"k,",signif(IGRA/1e3,3),"k)"))
  # print(head(intersection))
  
  # affordability frontier
  afford_frontier_edges <- with(list(
          x_step=diff(sort(unique(intersection$return_rate_CTb_2nd)))[1],
          y_step=diff(sort(unique(intersection$prevalence)))[1]), 
    intersection %>% 
    group_by(return_rate_CTb_2nd) %>% 
    summarise(prevalence=min(prevalence[CTb<20e3])) %>%
    mutate(x_left=return_rate_CTb_2nd - x_step/2,
    x_right=return_rate_CTb_2nd + x_step/2,
    y_bottom=prevalence-y_step/2,
    y_top=prevalence+y_step/2 ) 
    ) %>%
    group_by(prevalence) %>%
    mutate(y_top=if_else(return_rate_CTb_2nd > min(return_rate_CTb_2nd), y_bottom, y_top) ) %>%
    ungroup() %>%
    mutate(y_top=if_else(prevalence == max(prevalence), y_bottom, y_top) )
  
    # frontier of ICER_CTb < ICER_QFT
  CTb_superior_frontier <- with(list(
    x_step=diff(sort(unique(intersection$return_rate_CTb_2nd)))[1],
    y_step=diff(sort(unique(intersection$prevalence)))[1]), 
    intersection %>% 
      group_by(prevalence) %>% 
      summarise(return_rate_CTb_2nd=min(return_rate_CTb_2nd[round(increm_ICER)<=0])) %>%
      mutate(x_left=return_rate_CTb_2nd - x_step/2,
             x_right=return_rate_CTb_2nd + x_step/2,
             y_bottom=prevalence-y_step/2,
             y_top=prevalence+y_step/2 ) ) %>%
      group_by(return_rate_CTb_2nd) %>%
      mutate(x_right=if_else(prevalence > min(prevalence), x_left, x_right) ) %>%
      ungroup() %>%
      mutate(x_right=if_else(return_rate_CTb_2nd == min(return_rate_CTb_2nd), x_left, x_right) )
  
# plot
intersection %>%
  ggplot(aes(x=return_rate_CTb_2nd, y=prevalence, 
               fill=increm_ICER/1e3)) +
  geom_tile(color="black") +
  geom_text(aes(label=label), size=3.5) +
  # scale_fill_gradient(low="white",high="darkgrey") +
  scale_fill_gradient2(low="blue",mid="white",high="red",midpoint=0) +
  scale_x_continuous(breaks=unique(intersection$return_rate_CTb_2nd),expand=expansion(0.01/2)) +
  scale_y_continuous(breaks=unique(intersection$prevalence),expand=expansion(0.01/2)) + 
  geom_segment(  data=bind_rows(
    afford_frontier_edges %>% mutate(group="afford", col="darkgreen"),
    CTb_superior_frontier %>% mutate(group="CTb", col="green")  ),
    aes(x=x_left, xend=x_right, y=y_bottom, yend=y_bottom, color=col),
    linewidth=1.2,inherit.aes=F) +
  geom_segment(  data=bind_rows(
    afford_frontier_edges %>% mutate(group="afford", col="darkgreen"),
    CTb_superior_frontier %>% mutate(group="CTb", col="green")  ),
    aes(x=x_left, xend=x_left, y=y_bottom, yend=y_top, color=col),
    linewidth=1.2, inherit.aes =F ) +
  scale_color_manual(values=c("darkgreen"="darkgreen","green"="green")) +
  labs(x="% return to 2nd appointment (90% for IGRA)", 
       y="% prevalence", fill="ΔICER (£k)",
       title="ICER ~ prevalence & % return for 2nd appointm. at equivalence price") +
  theme_bw() + l_plot$standard_theme + 
  theme(legend.box.background=element_rect(color="black",fill=NA)) + # legend.position="top",
  guides(fill=guide_colorbar(barwidth=1/2,barheight=10))
})

# save
if (F) {
  ggsave("output/ICER_unitprice_CTb_equiv_price_heatmap.png", width=33,height=22,units="cm")
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# line plot
# what is the breakeven ICER at different levels of prevalence?
# since I didnt scan in unit prices here, it's only at equal (90%)
# return rate that the ICERs are the same and 
# here the (equiv) unit price is also the same

# PLOT
left_join(
    list_cea_parscan %>% bind_rows(),
    param_grid %>% rownames_to_column(var="k_it") %>% 
      mutate(k_it=as.numeric(k_it))
    ) %>%
    filter(term %in% "incr_cost_per_QALY") %>% 
    select(!c(diff_CTb_IGRA)) %>%
    mutate(diff=CTb-IGRA) %>%
    group_by(prevalence) %>%
    filter(diff %in% min(abs(diff))) %>% 
    ungroup() %>%
    filter(prevalence>=0.85/100) %>%
    # pivot_longer(c(IGRA,CTb),names_to="test_type",values_to="ICER") %>%
  ggplot(aes(x=100*prevalence,y=CTb/1e3)) + # ,group=test_type,color=test_type
    # facet_wrap(~prevalence) + 
    geom_line() + geom_point() +
    geom_hline(yintercept=20,linewidth=1/2,color="red") +
    scale_y_continuous(breaks=seq.default(10,120,10)) +
    xlab("% prevalance") + ylab("ICER (thousand £)") + 
    ggtitle(paste0("treatment uptake=",l_par$TPT_uptake*100,"%, ",
                   "2nd appointm. return rate=",l_par$return_rate_2nd_app$IGRA*100,"%")) +
    theme_bw() + l_plot$standard_theme
# scale_y_log10() +
# save
if (F) {
  ggsave("output/ICER_at_equiv_price_preval.png", width=33,height=22,units="cm")
}
