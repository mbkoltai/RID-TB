### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
# Cascade parameters same (and co-varying) for CTb and QFT

# if both parameters (r_ret,r_acc) equal --> up to what unit price C-Tb is cost saving?
# LINE PLOT

local({
  sel_pos <- c(5,10,20,40)
  min_uptake <- 45
  
  p <- within(expand.grid(
    r_ret_test2=(min_uptake:100)/100, # x=67.1,y=12.92,
    r_pos=(5:40)/100), {
      max_CTb_unitprice <- 25 - r_ret_test2*(19.2-6*r_pos) }) %>%
    filter((r_pos*100) %in% sel_pos) %>%
    ggplot(aes(x=r_ret_test2*100,y=max_CTb_unitprice,
               group=r_pos*100,color=factor(r_pos*100))) +
    geom_line(linewidth=1) +
    annotate(geom="point",x=sqrt(min_uptake/100)*100,y=12.92,size=4,alpha=2/3) +
    annotate(geom = "text",x=sqrt(min_uptake/100)*100,y=13.35,label="£12.92",size=7) +
    scale_color_manual(values = colorRampPalette(c("pink", "red"))(length(sel_pos))) +
    scale_x_continuous(breaks=8:20*5) +
    scale_y_continuous(limits=c(0,NA),breaks=0:10*2,expand=expansion(0.02)) +
    labs(x="return rate (%)",y="maximum unit price for C-Tb (£)",
         color="% LTBI positivity"  ) + # guides(color=guide_colorsteps(position="inside")) +
    theme_bw() + l_plot$standard_theme +
    theme(legend.position="top") # legend.position="inside",
  print(p)
  # save
  if (F) {
    paste0("output/full_cea_model/CTb_unitprice_ident_casc_pars.png") %>% 
      ggsave(width=28,height=22,units="cm")
  }
})

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# HEATMAP of same (r_ret - positivity, color code is max CTb unit price)

local({
  df_plot <- within(expand.grid(
    p_unit_CTb = 5:25,
    r_ret_test2 = (45:100)/100,
    r_pos = (10:40)/100), {
      increm_cost <- (p_unit_CTb+r_ret_test2*(r_pos*50.9+(1-r_pos)*19.2)) -
        (25+r_ret_test2*r_pos*37.7) }) %>%
    group_by(p_unit_CTb) %>%
    filter(any(increm_cost<=0)) %>%
    group_by(r_pos,r_ret_test2) %>%
    summarise(p_unit_max={val<-max(p_unit_CTb[increm_cost<=0],na.rm=T); 
    ifelse(is.finite(val),val,NA)} )
  n_disp=5
  
  # render plot
  p <- df_plot %>% 
    filter((round(r_ret_test2*100) %% n_disp==0) & (round(r_pos*100) %% n_disp==0)) %>%
    ggplot(aes(x=r_ret_test2*100, y=r_pos*100)) +
    # geom_line() +
    geom_tile(aes(fill=p_unit_max), color="white",linewidth=0.2) +
    geom_text(aes(label = round(p_unit_max, 1)), size=7) +
    scale_fill_gradient2(name = "C-Tb\nmaximum\nunit price (£)",
                         low="blue",mid="white",high = "red",breaks=seq(6,18,by=2),
                         guide=guide_colorbar(ticks=T,frame.colour="black",ticks.colour="black",barheight=15)) +
    annotate(geom="point",x=67.1,y=20,color="blue",size=9,alpha=1/2) + # stroke=3,
    labs(x="return rate (%) for 2nd appointment",y="positivity (%)") +
    scale_x_continuous(breaks=seq.default(40,100,5),expand=expansion(0.01)) +
    scale_y_continuous(breaks=seq.default(10,40,5),expand=expansion(0.01)) +
    theme_bw() + 
    theme(panel.grid=element_blank(),axis.text=element_text(size=10) ) +
    l_plot$standard_theme
  
  if (F) {
    paste0("output/full_cea_model/CTb_unitprice_ident_casc_pars_heatmap.png") %>% 
      ggsave(width=28,height=22,units="cm")  }
  print(p)
  
})

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# highest unit price that's cost saving
# in this scenario, the cascade parameters of C-Tb and QFT
# are identical, so the only comparison we make is in the incremental cost,
# asking up to what unit price C-Tb is cost saving

local({
  
  save_flag <- T
  min_uptake <- 45
  ctb_cost_2nd_app_posit <- 50.9
  ctb_cost_2nd_app_negat <- 19.2
  qft_cost_2nd_app_posit <- 37.7
  test_unit_cost <- 25
  
  # 1st plot
  df_plot <- within(expand.grid(
    p_unit_CTb=5:test_unit_cost,
    r_ret_test2=(min_uptake:100)/100,
    r_pos=(10:40)/100), {
      increm_cost <- (p_unit_CTb+r_ret_test2*(
        r_pos*ctb_cost_2nd_app_posit+(1-r_pos)*ctb_cost_2nd_app_negat)) -
        (test_unit_cost+r_ret_test2*r_pos*qft_cost_2nd_app_posit) }) %>%
    group_by(p_unit_CTb) %>%
    filter(any(increm_cost<=0)) %>%
    group_by(r_pos,r_ret_test2) %>%
    summarise(p_unit_max={val<-max(p_unit_CTb[increm_cost<=0],na.rm=T); 
    ifelse(is.finite(val),val,NA)} )
  n_disp=5
  
  equiv_posit_range <- c(18, 22)
  
  # render plot
  p1 <- df_plot %>% 
    filter( (round(r_ret_test2*100) %% n_disp==0) & 
              (round(r_pos*100) %% n_disp==0) ) %>%
    ggplot(aes(x=r_ret_test2*100, y=r_pos*100)) +
    geom_tile(aes(fill=p_unit_max), color="white",linewidth=0.2) +
    # geom_tile(data=. %>% filter(r_pos==0.2),fill=NA,color="blue",linewidth=1/2) +
    geom_rect(xmin=min_uptake-2.5,xmax=102.5,
              ymin=equiv_posit_range[1]-0.5,ymax=equiv_posit_range[2]+0.5,
              color="blue",fill=NA) +
    geom_text(aes(label=round(p_unit_max, 1)), size=7) +
    scale_fill_gradient2(name="C-Tb maximum unit price (£)",
                         low="blue",mid="white",high="red",breaks=seq(6,18,by=2),
                         guide=guide_colorbar(ticks=T,frame.colour="black",
                                              title.position="top",ticks.colour="black",barwidth=20)) +
    annotate(geom="point",x=67.1,y=20,color="blue",size=6,alpha=1/2) + # stroke=3,
    labs(x="return rate (%) for 2nd appointment",y="positivity (%)") +
    scale_x_continuous(breaks=seq.default(min_uptake-5,100,5),expand=expansion(0.01)) +
    scale_y_continuous(breaks=seq.default(10,min_uptake-5,5),expand=expansion(0.01)) +
    theme_bw() + l_plot$standard_theme + 
    theme(panel.grid=element_blank(),axis.text=element_text(size=10),
          legend.position="top",axis.title.x=element_blank())
  
  # second plot
  all_results_single_incremental_case_vary <- read_csv(
    file.path("files_for_figs",
              "QFT_CTb_covary", 
              "all_results_single_incremental_case_vary.csv") )
  
  p2 <- all_results_single_incremental_case_vary %>%
    mutate(QALY_gain=max(`QALY loss itv`)-`QALY loss itv`,
           test_2nd=test_2nd*100,start=start*100) %>%
    group_by(start,test_2nd) %>%
    mutate(min_abs_increm_cost=min(abs(`Incremental cost`)),
           min_abs_increm_cost_tr_val=abs(`Incremental cost`) %in% min_abs_increm_cost) %>%
    summarise(
      trval_posit_increm=any(`Incremental cost`>=0),
      increm_cost=ifelse(trval_posit_increm,
                         `Incremental cost`[min_abs_increm_cost_tr_val], NA),
      max_c_ctb=ifelse(trval_posit_increm,
                       c_ctb[min_abs_increm_cost_tr_val], NA),
      QALY_gain=ifelse(trval_posit_increm,
                       QALY_gain[min_abs_increm_cost_tr_val], NA)
    ) %>%
    ungroup() %>% 
    mutate(max_c_ctb=ifelse(is.infinite(max_c_ctb),NA, max_c_ctb)) %>%
    filter(test_2nd>=min_uptake) %>%
    group_by(test_2nd) %>%
    summarise(max_c_ctb=first(max_c_ctb), # unique(max_c_ctb),
              QALY_gain=mean(QALY_gain)) %>%
    pivot_longer(!test_2nd) %>%
    mutate(name=ifelse(grepl("max",name),
                       "maximum unit price (£)\nwhere C-Tb cost-saving",
                       "QALY gain relative to baseline") ) %>%
    filter(grepl("QALY",name)) %>%
    ggplot(aes(x=test_2nd,y=value)) + 
    facet_wrap(~name,scale="free_y") +
    geom_point() + geom_smooth(method="lm") +
    scale_x_continuous(breaks=9:20*5) + scale_y_continuous(breaks=1:20) +
    ylab("QALY gain") + # xlab("return rate (%)") + 
    theme_bw() + l_plot$standard_theme + theme(axis.title.x=element_blank())
  
  p_all <- plot_grid(
    plot_grid(p1, p2, ncol=2),
    ggdraw() + draw_label("% return for 2nd C-Tb test",
                          size=22, x=0.5, hjust=0.5, vjust=0.5),
    ncol=1, rel_heights=c(1,0.08) )
  
  print(p_all)
  
  # SAVE
  if (save_flag) {
    file.path("output/full_cea_model", # subfolder_name,
              "max_unitpriceheatmap_QALYgain_covar_params.png") %>% 
      ggsave(width=36,height=18,units="cm")
  }
  
}
)
