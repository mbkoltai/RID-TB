# full CEA evaluation
simple_cea_flag=F
source("functions/cea_functions.R")
# library(ggnewscale)  # for multiple fill scales

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
# 1st case: cascade parameters same (and co-varying) for CTb and QFT

# if both parameters (r_ret,r_acc) equal, 
# then up to what unitprice of C-Tb it's cost saving?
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
  if (T) {
  paste0("output/full_cea_model/CTb_unitprice_ident_casc_pars.png") %>% 
    ggsave(width=28,height=22,units="cm")
  }
})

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

if (T) {
  paste0("output/full_cea_model/CTb_unitprice_ident_casc_pars_heatmap.png") %>% 
    ggsave(width=28,height=22,units="cm")  }
print(p)
})

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# highest unit price that's cost saving

with(list(),{
p1 <- local({
  min_uptake <- 45
  df_plot <- within(expand.grid(
  p_unit_CTb=5:25,
  r_ret_test2=(min_uptake:100)/100,
  r_pos=(10:40)/100), {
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
  geom_tile(aes(fill=p_unit_max), color="white",linewidth=0.2) +
  # geom_tile(data=. %>% filter(r_pos==0.2),fill=NA,color="blue",linewidth=1/2) +
  geom_rect(xmin=min_uptake-1.5,xmax=102.5,
            ymin=17.5,ymax=22.5,color="blue",fill=NA) +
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

# print(p)
})


p2 <- all_results_single_incremental_case_vary %>%
  mutate(QALY_gain=max(`QALY loss itv`)-`QALY loss itv`,
         test_2nd=test_2nd*100,start=start*100) %>%
  group_by(start,test_2nd) %>%
  mutate(min_abs_increm_cost=min(abs(`Incremental cost`)),
    min_abs_increm_cost_tr_val=abs(`Incremental cost`) %in% min_abs_increm_cost) %>%
  summarise(trval_posit_increm=any(`Incremental cost`>=0),
    increm_cost=ifelse(trval_posit_increm,`Incremental cost`[min_abs_increm_cost_tr_val], NA),
    max_c_ctb=ifelse(trval_posit_increm, c_ctb[min_abs_increm_cost_tr_val], NA),
    QALY_gain=ifelse(trval_posit_increm, QALY_gain[min_abs_increm_cost_tr_val], NA)
    ) %>%
  ungroup() %>% 
  mutate(max_c_ctb=ifelse(is.infinite(max_c_ctb),NA, max_c_ctb)) %>%
  filter(test_2nd>=min_uptake) %>%
  group_by(test_2nd) %>%
  summarise(max_c_ctb=unique(max_c_ctb),
            QALY_gain=mean(QALY_gain)) %>%
  pivot_longer(!test_2nd) %>%
  mutate(name=ifelse(grepl("max",name),
    "maximum unit price (£)\nwhere C-Tb cost-saving",
    "QALY gain relative to baseline") ) %>%
  filter(grepl("QALY",name)) %>%
ggplot(aes(x=test_2nd,y=value)) + 
  facet_wrap(~name,scale="free_y") +
  geom_point() + geom_smooth(method="lm") +
  scale_x_continuous(breaks=9:20*5) + scale_y_continuous(breaks=5:20) +
  ylab("QALY gain") + # xlab("return rate (%)") + 
  theme_bw() + l_plot$standard_theme + theme(axis.title.x=element_blank())

p_all <- plot_grid(
  plot_grid(p1, p2, ncol=2),
  ggdraw() + draw_label("% return for 2nd C-Tb test",
                        size=22, x=0.5, hjust=0.5, vjust=0.5),
  ncol=1, rel_heights=c(1,0.04) )

print(p_all)
# SAVE
  if (T) {
  file.path("output/full_cea_model", subfolder_name,
    "max_unitpriceheatmap_QALYgain_covar_params.png") %>% 
    ggsave(width=36,height=18,units="cm")
  }
}
)
  
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###  
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###  
# 2nd SCENARIO
# cascade parameters fixed for QFT, varying for C-Tb

subfolder_name <- "uptakeval0.45incr0.02_pricemin15max25incr2.5_negretrate0"
all_results_single_incremental_case <- read_csv( 
  file.path("../cTB_cea_UK/results",subfolder_name,
    "all_results_single_incremental_case.csv") )


# REL.SHIP btwn inb and ICER
if (F) {
with(
  subset(all_results_single_incremental_case,
         ICER >= quantile(ICER, 0.025) & ICER <= quantile(ICER, 0.975) &
         inb  >= quantile(inb, 0.025) & inb  <= quantile(inb, 0.975)),{
  plot(ICER, inb)
     abline(h=0, col="red")  # horizontal line at y=0
    abline(v=0, col="red")  }) # vertical line at x=0
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# DISCRETE heatmap of ICERs/cost. eff regions
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness
# COLOR CODE by cost eff region

local({
  fill_cols <- c(
    "QALY loss"="snow", # 1
    "QALY same,\ncost higher"="red",  # 2
    "QALY same,\ncost same"="black", # 3
    "QALY same,\ncost lower"="lightblue", # 4
    "QALY gain,\nICER>£20k"="pink",      # 5
    "QALY gain,\nICER≤£20k"="steelblue", # 6
    "QALY gain,\ncost saving"="lightgreen") # 7
  
  # strings, settings
  for (sel_var in c("NMB_label","QALY_label","ICER_label","increm_cost_label")) {
  
  sel_var_file <- gsub("_label","",sel_var)
  sel_var_string <- if (grepl("NMB", sel_var)) {"net monetary benefit (thousand £)"
  } else if (grepl("cost", sel_var)) { "incremental cost (thousand £)"
  } else if (grepl("QALY", sel_var)) { "QALY gains (per 10k ppl)"
  } else if (grepl("ICER", sel_var)) { "ICER (thousand £)"
  } else { gsub("_label", "", sel_var) }
  # THRESHOLDS under which we say cost/qaly is the SAME
  qaly_pps_thr <- 5e-5; incr_cost_thr <- 0.1
  
  n_ppl_sim <- 1e4; wtp_val <- 2e4; n_disp_row <- 5
  qft_uptake_pct <- with(all_results_single_incremental_case,min(start))
  axes_breaks <- seq.default(qft_uptake_pct*100,100,5)
  axes_lim <- c(qft_uptake_pct*100-1,100)
  # strings
  title_str <- paste0("C-Tb vs QFT: ", sel_var_string)
  subtitle_str <- paste0("━━ final uptake same as QFT (",
                         qft_uptake_pct*100,"%). ", # "\n",
                         "● both return (",sqrt(qft_uptake_pct)*100,
                          "%) and treatment acceptance (",
                          sqrt(qft_uptake_pct)*100,"%) same as for QFT")
  caption_string <- paste0(
                  "QALY gain/loss threshold=",qaly_pps_thr,
                  ", increm. cost gain/loss threshold=£",
                  incr_cost_thr," (per capita)")
  
  # create dataframe
  all_data <- all_results_single_incremental_case %>%
      mutate(start=start*100, test_2nd=test_2nd*100) %>%
    group_by(start) %>%
    mutate(start_num=start,start=paste0(start,"%"),
      label_text=case_when(
        # qaly loss
        `Incremental QALY`/n_ppl_sim < -qaly_pps_thr ~ names(fill_cols)[1], # -qaly_pps_thr
        # qaly same, cost higher
        `Incremental cost`/n_ppl_sim > incr_cost_thr & 
              abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[2],
        # qaly same, cost same
        abs(`Incremental cost`/n_ppl_sim) < incr_cost_thr &
          abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[3],
        # QALY SAME, cost lower
        abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr &  #
        `Incremental cost`/n_ppl_sim < -incr_cost_thr ~ names(fill_cols)[4],
        # QALY gain, not cost eff
        ICER > wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
          `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[5],
        # qaly gain, cost effective, positive cost
        ICER > 0 & ICER <= wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
              `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[6],
        # qaly gain, net cost saving
        `Incremental cost`/n_ppl_sim < incr_cost_thr & 
          `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[7] ),
      unit_price_lab=factor(paste0("£",c_ctb),
                      levels=paste0("£",unique(.data$c_ctb))) ) %>%
  group_by(label_text) %>%
    mutate(row_id=row_number(),
           label_flag = (label_text %in% names(fill_cols)[c(4:7)]) & 
              (round(start_num) %% n_disp_row==0) & (round(test_2nd) %% n_disp_row == 0) & 
              test_2nd<axes_lim[2] & start_num<axes_lim[2]  ) %>%
    group_by(start_num) %>%
    mutate(label_min_qaly=min(`Incremental QALY`[`Incremental QALY`>0]),
            label_min_qaly=`Incremental QALY`==label_min_qaly & 
              (round(start_num) %% n_disp_row == 0) & start_num<axes_lim[2] & 
              label_text %in% names(fill_cols)[2:4],
            label_min_qaly_ind=min(test_2nd[label_min_qaly]),
            label_flag_min_ind=min(test_2nd[label_flag])    ) %>%
    ungroup() %>%
    mutate(sparse_flag=(test_2nd == label_flag_min_ind) & abs(test_2nd-label_min_qaly_ind)<5,
      ICER_k=ifelse(abs(ICER/1e3)>10,round(ICER/1e3),round(ICER/1e3,1)),
           ICER_label=ifelse((label_flag & !sparse_flag) | label_min_qaly, 
                        paste0(as.character(ICER_k),"k"),""),
           ICER_label=ifelse( ((label_flag & !sparse_flag) | label_min_qaly) & ICER<0,"<0",ICER_label),
           QALY_label=ifelse( (label_flag & !sparse_flag) | label_min_qaly, # 
             as.character(round(`Incremental QALY`,1)),""),
           NMB_label=ifelse(label_flag, paste0(round(inb/1e3),"k"),""),
           increm_cost_label=ifelse((label_flag & !sparse_flag) | label_min_qaly,
             paste0(round(`Incremental cost`/1e3),"k"),""),
           unit_price_lab=factor(paste0("unit price=£",c_ctb),
                     levels=paste0("unit price=£",unique(.data$c_ctb))) )  %>% 
    filter(c_ctb %in% seq.default(8,max(c_ctb),4))
  levels(all_data$label_text) <- names(fill_cols)

# PLOT
p <- all_data %>%
  filter((start_num >= axes_lim[1] & start_num <= axes_lim[2]) & 
           (test_2nd >= axes_lim[1] & test_2nd <= axes_lim[2]) ) %>%
  mutate(text_highlight=case_when(
    (grepl("ICER",sel_var) & ICER>2e4) | 
    (grepl("QALY",sel_var) & `Incremental QALY`<0) |  
    (grepl("NMB",sel_var) & inb<0) |
    (grepl("cost",sel_var) & ICER>2e4)  ~ "red",
    (grepl("cost",sel_var) & `Incremental cost`<0) |
    (grepl("ICER",sel_var) & ICER<0) ~ "blue", .default="black")   ) %>%
ggplot(aes(x=test_2nd,y=start_num)) +
  facet_wrap(~unit_price_lab,scale="free_y") +
  geom_tile(aes(fill=label_text), alpha=1/2, linewidth=0.1,color="white") +
  scale_fill_manual(values=fill_cols) +
  
  # LABELS
  geom_text(aes(label=.data[[sel_var]],color=I(text_highlight) ),show.legend=F) + 
  # QFT uptake rate
  # equiv point
  geom_point(x=sqrt(qft_uptake_pct)*100,y=sqrt(qft_uptake_pct)*100,shape=19, # fill="blue",
              alpha=1/2,size=5,show.legend=F,inherit.aes=F) + # color="blue",
  # equivalent uptake
  stat_function(fun=function(x) 100*(qft_uptake_pct*100)/x,alpha=2/3) +
  scale_x_continuous(breaks=axes_breaks,limits=axes_lim,expand=expansion(0.01)) +
  scale_y_continuous(breaks=axes_breaks,limits=axes_lim,expand=expansion(0.01)) +
  labs(x="% return for 2nd C-Tb test",y="% accept treatment (if test +ve)",
      fill="", title=title_str, subtitle=subtitle_str,
      caption=caption_string) +
  theme_bw() + l_plot$standard_theme +
  theme(plot.caption=element_text(size=12),
        legend.position="top",
        legend.key=element_rect(colour="black",size=0.2) ) +
    guides(fill=guide_legend(nrow=1))
# SAVE
if (T) {
  paste0("output/full_cea_model/", subfolder_name,
    "/test2return_treatm_acc_plane_",sel_var_file,".png") %>%
    ggsave(width=38,height=22,units="cm") 
  }
print(p)

  } # end of for loop
} )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# PLOT DISCRETE heatmap of ICERs/cost. eff regions
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness
# ALL vars on one plot

local({
  
  all_sel_var_names <- paste0(c("NMB","increm_cost","QALY","ICER"),"_label")
  
  fill_cols <- c(
    "QALY loss"="snow", # 1
    "QALY same,\ncost higher"="pink",  # 2
    "QALY same,\ncost same"="black", # 3
    "QALY same,\ncost lower"="lightblue", # 4
    "QALY gain,\nICER>£20k"="red",      # 5
    "QALY gain,\nICER≤£20k"="lightgreen", # 6
    "QALY gain,\ncost saving"="steelblue") # 7
  
  # unit prices to show
  sel_price_vals <- unique(all_results_single_incremental_case$c_ctb) # seq.default(10,25,1.5)
  
  # strings, settings
  qaly_pps_thr <- 5e-5
  incr_cost_thr <- 0.1
  n_ppl_sim <- 1e4 # sel_treatm_acc_vals <- c(48,50,55,60,67,75)
  wtp_val <- 2e4
  n_disp_row <- 5
  
  qft_uptake_pct <- with(all_results_single_incremental_case,min(start))
  axes_breaks <- seq.default(qft_uptake_pct*100,100,by=10)
  axes_lim <- c(qft_uptake_pct*100-1,100)
  
  # title_str <- paste0(sel_var_string, ": C-Tb vs QFT")
  subtitle_str <- paste0("━━ final uptake same as QFT (",qft_uptake_pct*100,"%). ",
                         "● both return (",sqrt(qft_uptake_pct)*100,
                          "%) and treatment acceptance (",
                          sqrt(qft_uptake_pct)*100,"%) same as for QFT")
  caption_string <- paste0(
                  "QALY gain/loss threshold=",qaly_pps_thr,
                  ", increm. cost gain/loss threshold=£",
                  incr_cost_thr," (per capita)")
  
  # create dataframe
  all_data <- all_results_single_incremental_case %>%
    mutate(start=start*100, test_2nd=test_2nd*100) %>%
    group_by(start) %>%
    mutate(start_num=start,start=paste0(start,"%"),
           label_text=case_when(
             # qaly loss
             `Incremental QALY`/n_ppl_sim < -qaly_pps_thr ~ names(fill_cols)[1], # -qaly_pps_thr
             # qaly same, cost higher
             `Incremental cost`/n_ppl_sim > incr_cost_thr & 
               abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[2],
             # qaly same, cost same
             abs(`Incremental cost`/n_ppl_sim) < incr_cost_thr &
               abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[3],
             # QALY SAME, cost lower
             abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr &  #
               `Incremental cost`/n_ppl_sim < -incr_cost_thr ~ names(fill_cols)[4],
             # QALY gain, not cost eff
             ICER > wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
               `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[5],
             # qaly gain, cost effective, positive cost
             ICER > 0 & ICER <= wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
               `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[6],
             # qaly gain, net cost saving
             `Incremental cost`/n_ppl_sim < incr_cost_thr & 
               `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[7] ) ) %>%
    group_by(label_text) %>%
    mutate(row_id=row_number(),
           label_flag = (label_text %in% names(fill_cols)[c(4:7)]) & 
              (round(start_num) %% n_disp_row==0) & (round(test_2nd) %% n_disp_row == 0) & 
              test_2nd<axes_lim[2] & start_num<axes_lim[2]  ) %>%
    group_by(start_num) %>%
    mutate(label_min_qaly=min(`Incremental QALY`[`Incremental QALY`>0]),
            label_min_qaly=`Incremental QALY`==label_min_qaly & 
              (round(start_num) %% n_disp_row == 0) & 
              start_num<axes_lim[2] & start_num>(axes_lim[1]+4) & 
              label_text %in% names(fill_cols)[2:4],
            label_min_qaly_ind=min(test_2nd[label_min_qaly]),
            label_flag_min_ind=min(test_2nd[label_flag])    ) %>%
    ungroup() %>%
    mutate(sparse_flag=(test_2nd == label_flag_min_ind) & abs(test_2nd-label_min_qaly_ind)<5,
      both_label_cons=(label_flag & !sparse_flag) | label_min_qaly,
      ICER_k=ifelse(abs(ICER/1e3)>10,round(ICER/1e3),round(ICER/1e3,1)),
      ICER_label=ifelse(both_label_cons, paste0(as.character(ICER_k),"k"),""),
      ICER_label=ifelse( both_label_cons & ICER<0,"<0",ICER_label),
      QALY_label=ifelse( both_label_cons, as.character(round(`Incremental QALY`,1)),""),
      NMB_label=ifelse(both_label_cons, paste0(round(inb/1e3),"k"),""), # inb>=0 &   
      increm_cost_label=ifelse(both_label_cons, paste0(round(`Incremental cost`/1e3),"k"),""),
      unit_price_lab=factor(paste0("unit price=£",c_ctb),
                     levels=paste0("unit price=£",unique(.data$c_ctb))) ) %>%
      filter(c_ctb %in% sel_price_vals ) # c(seq.default(8,20,4),14)
levels(all_data$label_text) <- names(fill_cols)
  
  # PLOT
  p <- all_data %>%
    filter((start_num >= axes_lim[1] & start_num <= axes_lim[2]) & 
             (test_2nd >= axes_lim[1] & test_2nd <= axes_lim[2]) ) %>%
    pivot_longer(cols=all_of(all_sel_var_names),
                names_to="sel_var_name",values_to="sel_var_lab") %>%
    mutate(text_highlight=case_when(
        # (grepl("ICER",sel_var_name) & ICER>2e4) | 
        # (grepl("QALY",sel_var_name) & `Incremental QALY`<0) |  
        # (grepl("NMB",sel_var_name) & inb<0) |
        # (grepl("cost",sel_var_name) & ICER>2e4)  ~ "red",
        (grepl("cost",sel_var_name) & `Incremental cost`<0) |
        (grepl("ICER",sel_var_name) & ICER<0) ~ "blue",
        .default="black"),
      sel_var_name=factor(gsub("_label","",sel_var_name),
                          levels=gsub("_label","",all_sel_var_names) ) ) %>%
ggplot(aes(x=test_2nd,y=start_num)) +
    facet_grid(sel_var_name~unit_price_lab,scale="free_y") +
    geom_tile(aes(fill=label_text),linewidth=0.1,alpha=1/2) +
    scale_fill_manual(values=fill_cols) +
    # LABELS
    geom_text(aes(label=sel_var_lab,color=I(text_highlight) ),show.legend=F) + 
    # QFT uptake rate
    # equiv point (both params same)
    geom_point(x=sqrt(qft_uptake_pct)*100,y=sqrt(qft_uptake_pct)*100,shape=19, # fill="blue",
              alpha=1/2,size=5,show.legend=F,inherit.aes=F) + # color="blue",
    # equivalent uptake curve
    stat_function(fun=function(x) 100*(qft_uptake_pct*100)/x,alpha=2/3) +
    scale_x_continuous(limits=axes_lim+1,breaks=axes_breaks,expand=expansion(0.01)) +
    scale_y_continuous(limits=axes_lim+1,breaks=axes_breaks,expand=expansion(0.01)) +
    scale_alpha_identity() +
    labs(x="% return for 2nd C-Tb test",y="% accept treatment (if test +ve)",
         fill="", alpha="",# subtitle=subtitle_str, # title=title_str, 
         caption=paste0(subtitle_str,"\n",caption_string)  ) +
    theme_bw() + l_plot$standard_theme +
    theme(plot.caption=element_text(size=12), # color="red",
          axis.text.x=element_text(angle=0), 
          legend.key=element_rect(colour="black",size=0.2),
          # legend.box.background=element_rect(color="black",linewidth=0.3),
          legend.text=element_text(size=16), legend.position="top") +
    guides(fill=guide_legend(nrow=1)) # ,alpha="none"
  print(p)
  
  # SAVE
  if (T) {
    file.path("output/full_cea_model", subfolder_name,
           "test2return_treatm_acc_plane_ALLVAR.png") %>%
      ggsave(width=38,height=28,units="cm")
  }
} )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# PLOT DISCRETE heatmap of ICERs/cost. eff regions
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness
# FOR SELECTED UNIT PRICE and METRICS (increm QALY, cost)

local({
  
  all_sel_var_names <- paste0(c("NMB","increm_cost","QALY","ICER"),"_label")
  
  fill_cols <- c(
    "QALY loss"="snow", # 1
    "QALY same,\ncost higher"="pink",  # 2
    "QALY same,\ncost same"="black", # 3
    "QALY same,\ncost lower"="lightblue", # 4
    "QALY gain,\nICER>£20k"="red",      # 5
    "QALY gain,\nICER≤£20k"="lightgreen", # 6
    "QALY gain,\ncost saving"="steelblue") # 7
  
  # strings, settings
  qaly_pps_thr <- 5e-5
  incr_cost_thr <- 0.1
  # title_str <- paste0(sel_var_string, ": C-Tb vs QFT")
  subtitle_str <- paste0("━━ final uptake same as QFT (45%). ", # "\n",
                         "● both return (67%) and treatment acceptance (67%) same as for QFT")
  n_ppl_sim <- 1e4; qft_uptake_pct <- 45
  # THRESHOLDS
  wtp_val <- 2e4; n_disp_row <- 5
  # axes breaks
  axes_breaks <- seq.default(qft_uptake_pct-5,100,10)
  axes_lim <- c(qft_uptake_pct-1,95)
  
  sel_unit_price <- 14
  # create dataframe
  all_data <- all_results_single_incremental_case %>%
    mutate(start=start*100, test_2nd=test_2nd*100) %>%
    group_by(start) %>%
    mutate(start_num=start,start=paste0(start,"%"),
           label_text=case_when(
             # qaly loss
             `Incremental QALY`/n_ppl_sim < -qaly_pps_thr ~ names(fill_cols)[1], # -qaly_pps_thr
             # qaly same, cost higher
             `Incremental cost`/n_ppl_sim > incr_cost_thr & 
               abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[2],
             # qaly same, cost same
             abs(`Incremental cost`/n_ppl_sim) < incr_cost_thr &
               abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[3],
             # QALY SAME, cost lower
             abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr &  #
               `Incremental cost`/n_ppl_sim < -incr_cost_thr ~ names(fill_cols)[4],
             # QALY gain, not cost eff
             ICER > wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
               `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[5],
             # qaly gain, cost effective, positive cost
             ICER > 0 & ICER <= wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
               `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[6],
             # qaly gain, net cost saving
             `Incremental cost`/n_ppl_sim < incr_cost_thr & 
               `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[7] ) ) %>%
    group_by(label_text) %>%
    mutate(row_id=row_number(),
           label_flag = (label_text %in% names(fill_cols)[c(4:7)]) & 
             (round(start_num) %% n_disp_row==0) & (round(test_2nd) %% n_disp_row == 0) & 
             test_2nd<axes_lim[2] & start_num<axes_lim[2]  ) %>%
    group_by(start_num) %>%
    mutate(label_min_qaly=if (any(`Incremental QALY`>0)) {
      min(`Incremental QALY`[`Incremental QALY` > 0])} else {NA},
      label_min_qaly=`Incremental QALY`==label_min_qaly & 
        (round(start_num) %% n_disp_row == 0) & label_text %in% names(fill_cols)[2:4] & 
        test_2nd<axes_lim[2] & start_num<axes_lim[2],
      label_min_qaly_ind=if (any(!is.na(test_2nd[label_min_qaly]))) {
        min(test_2nd[label_min_qaly], na.rm=TRUE)} else {NA_real_},
      label_flag_min_ind=if (any(!is.na(test_2nd[label_flag]))) {
        min(test_2nd[label_flag],na.rm=T)} else {NA_real_}
    ) %>%
    ungroup() %>%
    mutate(sparse_flag=(test_2nd == label_flag_min_ind) & abs(test_2nd-label_min_qaly_ind)<3,
           truth_crit=(label_flag & !sparse_flag) | label_min_qaly,
           ICER_k=ifelse(abs(ICER/1e3)>10,round(ICER/1e3),round(ICER/1e3,1)),
           ICER_label=ifelse(truth_crit, paste0(as.character(ICER_k),"k"),""),
           ICER_label=ifelse( (truth_crit) & ICER<0,"<0",ICER_label),
           # label_flag & ICER<0 & `Incremental QALY`>qaly_pps_thr,"<0",ICER_label),
           QALY_label=ifelse( truth_crit, # 
                              as.character(round(`Incremental QALY`,1)),""), #  & `Incremental QALY`>=0
           NMB_label=ifelse(truth_crit, 
                            paste0(round(inb/1e3),"k"),""), # inb>=0 &   
           increm_cost_label=ifelse(truth_crit,
                paste0(round(`Incremental cost`/1e3),"k"),""),  # & `Incremental QALY`>=0
           unit_price_lab=factor(paste0("unit price=£",c_ctb),
                                 levels=paste0("unit price=£",unique(.data$c_ctb))) ) %>%
    filter(c_ctb %in% sel_unit_price)
  
  levels(all_data$label_text) <- names(fill_cols)
  
  # PLOT
  p <- all_data %>%
    filter((start_num >= axes_lim[1] & start_num <= axes_lim[2]) & 
             (test_2nd >= axes_lim[1] & test_2nd <= axes_lim[2]) ) %>%
    pivot_longer(cols=all_of(all_sel_var_names),
                 names_to="sel_var_name",values_to="sel_var_lab") %>%
    mutate(text_highlight=case_when(
      (grepl("ICER",sel_var_name) & ICER>2e4) | 
        (grepl("QALY",sel_var_name) & `Incremental QALY`<0) |  
        (grepl("NMB",sel_var_name) & inb<0)  ~ "red",
      (grepl("cost",sel_var_name) & `Incremental cost`<0) |
        (grepl("ICER",sel_var_name) & ICER<0) ~ "blue", .default="black"),
      sel_var_name=factor(gsub("_label","",sel_var_name),
                          levels=gsub("_label","",all_sel_var_names) ) ) %>%
    filter(grepl("QALY|increm",sel_var_name)) %>%
    mutate(sel_var_name=gsub("QALY","incremental QALY ",gsub("increm_","incremental ",sel_var_name)),
           sel_var_lab=gsub("QALY","incremental QALY ",gsub("increm_","incremental ",sel_var_lab) ) ) %>%
    ggplot(aes(x=test_2nd,y=start_num)) +
    facet_wrap(~sel_var_name,nrow=1) +
    geom_tile(aes(fill=label_text), alpha=1/2, linewidth=0.1) +
    scale_fill_manual(values=fill_cols) +
    stat_function(fun=function(x) qft_uptake_pct*100/x,alpha=2/3) +
    # LABELS
    geom_text(aes(label=sel_var_lab,color=I(text_highlight) ),show.legend=F) + 
    ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
    # DIAGONAL
    # 1/1
    annotate("text",x=sqrt(0.45)*100-6,y=sqrt(0.45)*100,label="Scenario 1",size=5) +
    annotate(geom="point",x=sqrt(0.45)*100,y=sqrt(0.45)*100,size=4,color="grey30") +
    annotate("segment",x=67.1,y=67.1,xend=68,yend=68,size=1,
             arrow=arrow(length=unit(0.25,"cm"))) +
    # 1/2
    annotate(geom="point",x=68,y=68,shape=21,color="red",alpha=0.6,size=7,stroke=2)+
    annotate("segment",x=68.5,y=68.5,xend=74.5,yend=74.5,size=1,
             arrow=arrow(length=unit(0.25,"cm"))) +
    # 1/3
    annotate(geom="point",x=75,y=75,shape=21,color="darkgreen",alpha=0.6,size=11,stroke=2) +
    ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
    # 2nd start point
    annotate(geom="point",x=90,y=50,shape=21,alpha=1/2,size=11,stroke=2) +
    annotate("text",x=90-7,y=50,label="Scenario 2",size=5) +
    # arrow
    annotate("segment",x=90,xend=90,y=51.5,yend=53.5,size=1, # 
             arrow=arrow(length=unit(0.25,"cm"))) +
    annotate(geom="point",x=90,y=55,shape=21,alpha=1/2,size=11,color="red",stroke=2) +
    # 2/3
    annotate("segment",x=90,xend=90,y=56.5,yend=68.5,size=1, # colour="red",
             arrow=arrow(length=unit(0.25,"cm"))) +
    annotate(geom="point",x=90,y=70,shape=21,alpha=1/2,size=11,color="darkgreen",stroke=2) +
    ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###  
    # 3rd start point
    annotate(geom="point",x=50,y=90,shape=21,alpha=1/2,size=11,stroke=2) +
    annotate("text",x=50,y=90+3,label="Scenario 3",size=5) +
    # arrow (3/2 point)
    annotate("segment",x=52,xend=58.5,y=90,yend=90,size=1,
             arrow=arrow(length=unit(0.25,"cm"))) +
    annotate(geom="point",x=60,y=90,shape=21,alpha=1/2,size=11,color="blue",stroke=2) +
    # arrow (3/3 point)
    annotate("segment",x=61.5,xend=73.5,y=90,yend=90,size=1,
             arrow=arrow(length=unit(0.25,"cm"))) +
    annotate(geom="point",x=75,y=90,shape=21,alpha=1/2,size=11,color="darkgreen",stroke=2) +
    ### AXES SETTINGS
    scale_x_continuous(limits=axes_lim+1,breaks=axes_breaks,expand=expansion(0.01)) + # 
    scale_y_continuous(limits=axes_lim+1,breaks=axes_breaks,expand=expansion(0.01)) + # limits=axes_lim,
    labs(x="% return for 2nd C-Tb test",y="% accept treatment (if test +ve)",
         fill="", caption=paste0("C-Tb unit price £",sel_unit_price)) + # 
    theme_bw() + l_plot$standard_theme +
    theme(plot.caption=element_text(size=12),
          axis.text.x=element_text(angle=0),
          legend.key=element_rect(colour="black",size=0.2),
          legend.text=element_text(size=16),legend.position="top") +
    guides(fill=guide_legend(nrow=1)) # 
  print(p)
  
  # SAVE
  if (F) {
    file.path("output/full_cea_model", subfolder_name,
           "test2return_treatm_acc_plane_ALLVAR_SEL_UNITPR.png") %>%
      ggsave(width=32,height=20,units="cm")
  }
  
} )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# continuous heatmap ALL VARIABLES

# PLOT continuous heatmap of ICERs/Increm QALY/NMB/Increm cost
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness

local( {
  all_sel_vars <- c("NMB_label","cost_label","QALY_label","ICER_label") # 
  list_plot <- list()
  # strings, settings
  for (sel_var in  all_sel_vars) {
    
    k_sel_var_num <- which(all_sel_vars %in% sel_var)
    sel_var_file <- gsub("_label","",sel_var)
    sel_var_string <- paste0(
      if (grepl("NMB", sel_var)) {  "net monetary benefit (£, per capita)"
      } else { gsub("_label", "", sel_var)   },
      if (grepl("QALY", sel_var)) {" gains (per 10k ppl)"} else {""},
      if (grepl("ICER", sel_var)) {" (thousand £)"} else {""},
      if (grepl("cost", sel_var)) { " (thousand £)" } else {""} )
    sel_var_string <- gsub("cost","Incremental cost",sel_var_string)
    qaly_pps_thr <- 1e-4
    incr_cost_thr <- 0.1
    title_str <- paste0("C-Tb vs QFT: NMB (thousand £), incremental cost (thousand £)\n",
                        "incremental QALYs, ICER (thousand £)")
    subtitle_str <- paste0("━━ final uptake same as QFT (45%)  ", # "\n",
                           "● both return (67%) and treatment acceptance (67%) same as for QFT")
    # "QFT treatment uptake=45%=(67% return rate) x (67% treatment acceptance)"
    caption_string <- paste0("QALY gain/loss threshold=",qaly_pps_thr,
                             ", increm. cost gain/loss threshold=£",incr_cost_thr," (per capita)")
    n_ppl_sim <- 1e4
    qft_uptake_pct <- 45
    wtp_val <- 2e4
    n_disp_row <- 9
    axes_breaks <- seq.default(qft_uptake_pct,100,10)
    axes_lim <- c(qft_uptake_pct-1,99)
    
    fill_cols <- c(
      "QALY loss"="snow", # 1
      "QALY same,\ncost higher"="pink",  # 2
      "QALY same,\ncost same"="black", # 3
      "QALY same,\ncost lower"="lightblue", # 4
      "QALY gain,\nICER>£20k"="red",      # 5
      "QALY gain,\nICER≤£20k"="steelblue", # 6
      "QALY gain,\ncost saving"="lightgreen") # 7
    
    # create dataframe
    all_data <- all_results_single_incremental_case %>%
      mutate(start=start*100, test_2nd=test_2nd*100) %>%
      # filter( round(start) %in% sel_treatm_acc_vals ) %>%
      group_by(start) %>%
      mutate(start_num=start,start=paste0(start,"%"),
             label_text=case_when(
               # qaly loss
               `Incremental QALY`/n_ppl_sim < -qaly_pps_thr ~ names(fill_cols)[1], # -qaly_pps_thr
               # qaly same, cost higher
               `Incremental cost`/n_ppl_sim > incr_cost_thr & 
                 abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[2],
               # qaly same, cost same
               abs(`Incremental cost`/n_ppl_sim) < incr_cost_thr &
                 abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[3],
               # QALY SAME, cost lower
               abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr &  #
                 `Incremental cost`/n_ppl_sim < -incr_cost_thr ~ names(fill_cols)[4],
               # QALY gain, not cost eff
               ICER > wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
                 `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[5],
               # qaly gain, cost effective, positive cost
               ICER > 0 & ICER <= wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
                 `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[6],
               # qaly gain, net cost saving
               `Incremental cost`/n_ppl_sim < incr_cost_thr & 
                 `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[7] ),
             unit_price_lab=factor(
               paste0("unit price=£",c_ctb),
               levels=paste0("unit price=£",
                  unique(.data$c_ctb)))  ) %>%
      group_by(label_text) %>%
      mutate(
        row_id=row_number(),
        label_flag=label_text %in% names(fill_cols)[c(2:7)] & 
          ((round(start_num)-1) %% n_disp_row==0) & ((round(test_2nd)-1) %% n_disp_row == 0) & 
          test_2nd<axes_lim[2] & start_num<axes_lim[2]) %>% 
      ungroup() %>%
      mutate(
        ICER_val_show=ifelse(`Incremental QALY`/n_ppl_sim>qaly_pps_thr,ICER/1e3,NA),
        ICER_k=ifelse(abs(ICER_val_show)>10,round(ICER_val_show),round(ICER_val_show,1)),
        ICER_lab_tr_val=label_flag & !is.na(ICER_val_show) & 
          `Incremental QALY`/n_ppl_sim>qaly_pps_thr,
        ICER_label=ifelse(ICER_lab_tr_val, paste0(as.character(ICER_k),"k"),""),
        ICER_label=ifelse(ICER<0 & ICER_lab_tr_val,"<0",ICER_label),
        QALY_val_show=`Incremental QALY`, # `Incremental QALY`/n_ppl_sim > qaly_pps_thr & 
        QALY_label=case_when(label_flag & QALY_val_show>=0 ~ as.character(signif(QALY_val_show,2)),T ~ ""),
        NMB_val_show=inb/1e3,
        NMB_label=ifelse(label_flag,paste0(round(NMB_val_show),"k"),""), #  & start_num<92
        cost_val_show=`Incremental cost`/1e3,
        cost_label=case_when( label_flag ~ paste0(round(cost_val_show),"k"), T ~ "")
      ) %>% filter(c_ctb %in% seq.default(10,22,4))
    levels(all_data$label_text) <- names(fill_cols)
    
    # PLOT
    list_plot[[k_sel_var_num]] <- all_data %>%
      filter((start_num>=axes_lim[1] & start_num<=axes_lim[2]) & 
               (test_2nd>=axes_lim[1] & test_2nd<=axes_lim[2]) ) %>%
      mutate(  text_highlight=case_when(
        (grepl("ICER",sel_var) & ICER>2e4) | 
          (grepl("QALY",sel_var) & `Incremental QALY`<0) |  
          (grepl("NMB",sel_var) & inb<0) |
          (grepl("cost",sel_var) & `Incremental cost`>0 & ICER>2e4)  ~ "red",
        (grepl("cost",sel_var) & `Incremental cost`<0) |
          (grepl("ICER",sel_var) & ICER<0) ~ "blue", .default="black") ) %>%
      ggplot(aes(x=test_2nd,y=start_num)) +
      facet_wrap(~unit_price_lab,nrow=1) +
      geom_tile(aes(fill=.data[[paste0(sel_var_file,"_val_show")]]), #   ICER_val_show
                alpha=1/2, linewidth=0.1) + # ,color="grey" linewidth=0.3
      scale_fill_gradient2(name=sel_var_file,
                    mid=0,low=if (grepl("ICER|increm",sel_var_file)) {"blue"} else {"red"},
                    high=if (grepl("ICER|increm",sel_var_file)) {"red"} else {"blue"},
                    guide=guide_colorbar(ticks=T,frame.colour="black",ticks.colour="black")) +
       # barwidth=1 # ,barheight=8
      stat_function(fun=function(x) qft_uptake_pct*100/x,alpha=2/3) + # ,color="blue"
      # LABELS
      geom_text(aes(label=.data[[sel_var]], color=I(text_highlight) ),show.legend=F) + 
      # QFT uptake rate
      geom_point(x=sqrt(0.45)*100,y=sqrt(0.45)*100,shape=19, # fill="blue",
                 alpha=1/2,size=5,show.legend=F,inherit.aes=F) + # color="blue",
      scale_x_continuous(breaks=axes_breaks,limits=axes_lim,expand=expansion(0.01)) +
      scale_y_continuous(breaks=axes_breaks,limits=axes_lim,expand=expansion(0.01)) +
      theme_bw() + l_plot$standard_theme + # labs() + 
      theme(plot.caption=element_text(size=12),
            legend.box.background=element_rect(color="black",size=0.3),
            legend.title=element_text(size=12),
            legend.text=element_text(size=9),
            legend.position="right")
    
    list_plot[[k_sel_var_num]] <- list_plot[[k_sel_var_num]] + 
      labs(x=NULL,y=NULL) + theme(plot.caption=element_blank(),
            plot.title=element_blank(),plot.subtitle=element_blank())
    
    if (k_sel_var_num>1) {
      list_plot[[k_sel_var_num]] <- list_plot[[k_sel_var_num]] + 
      labs(x=NULL,y=NULL) + 
      theme(plot.caption=element_blank(),
            plot.title=element_blank(),plot.subtitle=element_blank(),
            strip.background=element_blank(),strip.text=element_blank() )
    }
    
    if (k_sel_var_num < 4) {
      list_plot[[k_sel_var_num]] <- list_plot[[k_sel_var_num]] + 
        labs(x=NULL,y=NULL) + 
        theme(axis.text.x=element_blank())
    }
    
  } # end of for loop
  # Global title + subtitle (top row)
  plot_title <- ggdraw() + draw_label(subtitle_str, size=14, x=0.5, hjust=0.5, y=0.5)
  
  # Global y-axis label (left column)
  y_axis_label <- ggdraw() +
    draw_label("% accept treatment", angle=90, x=0.7, y=0.6, size=18)
  
  # Plot body (4 stacked plots)
  plot_body <- plot_grid(
    ggdraw() + draw_plot(list_plot[[1]], height=1),
    ggdraw() + draw_plot(list_plot[[2]], height=1),
    ggdraw() + draw_plot(list_plot[[3]], height=1),
    ggdraw() + draw_plot(list_plot[[4]], height=1),
    ncol=1
  )
  
  # Wrap y-label + plots together
  center <- plot_grid(y_axis_label, plot_body,
                      ncol=3, rel_widths=c(0.03, 1,0.01) )
  
  # Global x-axis label (bottom row)
  x_axis_label <- ggdraw() +
    draw_label("% return for 2nd C-Tb test",size=16,x=0.5,hjust=0.5,y=0.7)
  
  # Final layout: title + center + x-axis
  final_plot <- plot_grid(
    plot_title, center, x_axis_label,
    ncol=1, rel_heights=c(0.04, 1, 0.04)  )
  
  # Print the final composed plot
  print(final_plot)
  
  # SAVE
  if (F) {
    file.path("output/full_cea_model", subfolder_name,
    "test2return_treatm_acc_plane_cont_col_ALL_VARS.png") %>%
      ggsave(width=38,height=28,units="cm")
    }
  print(p)
} )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# continuous heatmap

# PLOT continuous heatmap of ICERs/Increm QALY/NMB/Increm cost
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness

with(list(), {
  
  # strings, settings
  for (sel_var in c("NMB_label","QALY_label","ICER_label","increm_cost_label")[3] ) {
    
    sel_var_file <- gsub("_label","",sel_var)
    sel_var_string <- paste0(
      if (grepl("NMB", sel_var)) {  "net monetary benefit (thousand £)"
      } else { gsub("_label", "", sel_var)   },
      if (grepl("QALY", sel_var)) {" gains (per 10k ppl)"} else {""},
      if (grepl("ICER", sel_var)) {" (thousand £)"} else {""},
      if (grepl("cost", sel_var)) { " (thousand £)" } else {""} )
    sel_var_string <- gsub("increm_cost","Incremental cost",sel_var_string)
    qaly_pps_thr <- 1e-4
    incr_cost_thr <- 0.1
    title_str <- paste0(sel_var_string, ": C-Tb vs QFT")
    subtitle_str <- paste0("━━ final uptake same as QFT (45%)","\n",
                           "● both return (67%) and treatment acceptance (67%) same as for QFT")
    # "QFT treatment uptake=45%=(67% return rate) x (67% treatment acceptance)"
    caption_string <- paste0("QALY gain/loss threshold=",qaly_pps_thr,
                             ", increm. cost gain/loss threshold=£",incr_cost_thr," (per capita)")
    n_ppl_sim <- 1e4
    qft_uptake_pct <- 45
    wtp_val <- 2e4
    n_disp_row <- 5
    axes_breaks <- seq.default(qft_uptake_pct,100,5)
    axes_lim <- c(qft_uptake_pct-1,95)
    
    fill_cols <- c(
      "QALY loss"="snow", # 1
      "QALY same,\ncost higher"="red",  # 2
      "QALY same,\ncost same"="black", # 3
      "QALY same,\ncost lower"="lightblue", # 4
      "QALY gain,\nICER>£20k"="pink",      # 5
      "QALY gain,\nICER≤£20k"="steelblue", # 6
      "QALY gain,\ncost saving"="lightgreen") # 7
    
    # create dataframe
    all_data <- all_results_single_incremental_case %>%
      mutate(start=start*100, test_2nd=test_2nd*100) %>%
      # filter( round(start) %in% sel_treatm_acc_vals ) %>%
      group_by(start) %>%
      mutate(start_num=start,start=paste0(start,"%"),
             label_text=case_when(
               # qaly loss
               `Incremental QALY`/n_ppl_sim < -qaly_pps_thr ~ names(fill_cols)[1], # -qaly_pps_thr
               # qaly same, cost higher
               `Incremental cost`/n_ppl_sim > incr_cost_thr & 
                 abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[2],
               # qaly same, cost same
               abs(`Incremental cost`/n_ppl_sim) < incr_cost_thr &
                 abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[3],
               # QALY SAME, cost lower
               abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr &  #
                 `Incremental cost`/n_ppl_sim < -incr_cost_thr ~ names(fill_cols)[4],
               # QALY gain, not cost eff
               ICER > wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
                 `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[5],
               # qaly gain, cost effective, positive cost
               ICER > 0 & ICER <= wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
                 `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[6],
               # qaly gain, net cost saving
               `Incremental cost`/n_ppl_sim < incr_cost_thr & 
                 `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[7] ),
             unit_price_lab=factor(paste0("unit price=£",c_ctb),
                    levels=paste0("unit price=£", unique(.data$c_ctb)))  ) %>%
      group_by(label_text) %>%
      mutate(
        row_id=row_number(),
        label_flag=label_text %in% names(fill_cols)[c(2:7)] & 
          (round(start_num) %% n_disp_row==0) & ( round(test_2nd) %% n_disp_row == 0) & 
          test_2nd<axes_lim[2] & start_num<axes_lim[2]) %>%
      ungroup() %>%
      mutate(
        ICER_lab_tr_val=`Incremental QALY`/n_ppl_sim>qaly_pps_thr, #  !is.na(ICER_val_show) 
        ICER_val_show=ifelse(ICER_lab_tr_val,ICER/1e3,NA), # 
        ICER_k=ifelse(abs(ICER_val_show)>100,round(ICER_val_show),round(ICER_val_show,1)),
        ICER_label=ifelse(label_flag & ICER_lab_tr_val, paste0(as.character(ICER_k),"k"),""),
        ICER_label=ifelse(label_flag & ICER<0 & `Incremental QALY`>qaly_pps_thr,"<0",ICER_label),
        QALY_val_show=`Incremental QALY`, # `Incremental QALY`/n_ppl_sim > qaly_pps_thr & 
        QALY_label=ifelse(label_flag & `Incremental QALY`>0, 
              as.character(signif(`Incremental QALY`,2)),""),
        # QALY_label=case_when(label_flag ~ as.character(signif(QALY_val_show,2)),T ~ ""),
        NMB_val_show=inb/1e3,
        NMB_label=case_when( label_flag ~ paste0("£",round(NMB_val_show)), T ~ ""),
        increm_cost_val_show=`Incremental cost`/1e3,
        increm_cost_label=case_when(label_flag  & `Incremental QALY`>0 ~ 
            paste0("£",round(increm_cost_val_show),"k"), T ~ "")  ) %>%
      filter(c_ctb %in% seq.default(10,22,4))
    levels(all_data$label_text) <- names(fill_cols)
    
    # PLOT
    p <- all_data %>%
      filter((start_num >= axes_lim[1] & start_num <= axes_lim[2]) & 
               (test_2nd >= axes_lim[1] & test_2nd <= axes_lim[2]) ) %>%
      mutate(text_highlight=case_when(
        (grepl("ICER",sel_var) & ICER>2e4) | 
          (grepl("QALY",sel_var) & `Incremental QALY`<0) |  
          (grepl("NMB",sel_var) & inb<0) |
          (grepl("cost",sel_var) & ICER>2e4)  ~ "red",
        (grepl("cost",sel_var) & `Incremental cost`<0) |
          (grepl("ICER",sel_var) & ICER<0) ~ "blue", .default="black") ) %>%
ggplot(aes(x=test_2nd,y=start_num)) +
      facet_wrap(~unit_price_lab) + # ,scale="free_y" 
      geom_tile(aes(fill=.data[[paste0(sel_var_file,"_val_show")]]), #   ICER_val_show
                alpha=1/2, linewidth=0.1) + # ,color="grey" linewidth=0.3
      scale_fill_gradient2(name=sel_var_file,
        mid=0,low=if (grepl("ICER|increm",sel_var_file)) {"blue"} else {"red"},
        high=if (grepl("ICER|increm",sel_var_file)) {"red"} else {"blue"},
        guide=guide_colorbar(ticks=T,
              frame.colour="black",ticks.colour = "black",
              barwidth = 0.6,barheight = 8)) +
      stat_function(fun=function(x) qft_uptake_pct*100/x,alpha=2/3) + # ,color="blue"
      # LABELS
      geom_text(aes(label=.data[[sel_var]],color=I(text_highlight) ),show.legend=F) + 
      # QFT uptake rate
      geom_point(x=sqrt(0.45)*100,y=sqrt(0.45)*100,shape=19, # fill="blue",
                 alpha=1/2,size=5,show.legend=F,inherit.aes=F) + # color="blue",
      scale_x_continuous(breaks=axes_breaks,limits=axes_lim,expand=expansion(0.01)) +
      scale_y_continuous(breaks=axes_breaks,limits=axes_lim,expand=expansion(0.01)) +
      labs(x="% return for 2nd C-Tb test",y="% accept treatment (if test +ve)",
           title=title_str, subtitle=subtitle_str) + # ,caption=caption_string
      theme_bw() + l_plot$standard_theme +
      theme(plot.caption=element_text(size=12), # color="red",
            # legend.key.height=unit(1.5,"lines"),
            # legend.text=element_text(margin=margin(t=3, b=3)) 
            legend.box.background=element_rect(color="black",size=0.3),
            legend.title=element_text(size=12),
            legend.text=element_text(size=9),
            legend.key.width=unit(0.5,"cm"),
            legend.key.height=unit(3,"cm") 
      )
    # SAVE
    if (F) {
      file.path("output/full_cea_model", subfolder_name,
        "test2return_treatm_acc_plane_cont_col_",
             sel_var_file,".png") %>% ggsave(width=38,height=22,units="cm") }
    print(p)
    
  } # end of for loop
} )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# cost-eff.ness plane
# x: incremental QALY, y: incremental cost

# PLOT
with(list(), {

  fill_cols <- c("QALY gain,\ncost saving"="lightgreen",
            "QALY gain,\nICER≤£20k"="steelblue",
            "QALY gain,\nICER>£20k"="pink",
            "QALY loss,\nhigher cost"="lightgrey",
            "QALY loss,\nlower cost"="grey")
  
  n_ppl_sim <- 1e4
  wtp_thresh <- 2e4
  scaling_fact <- 1e3
  
all_df <- all_results_single_incremental_case %>%
      mutate(start=start*100) %>%
      filter( round(start) %in% c(48,50,52,60,67,80) & 
             c_ctb %in% c(8,10,12,16,20)) %>%
  group_by(start) %>%
  filter(`Incremental QALY`>= 0) %>% # -max(`Incremental QALY`)/20
  mutate(start=paste0(start,"%"), test_2nd=test_2nd*100,
           ICER_label=case_when(
              ICER<0 & `Incremental QALY`>0 ~ "",
              ICER>0 & `Incremental QALY`>0 ~ as.character(round(ICER/1e3,1)) ) ) 
# %>% mutate(`Incremental QALY`=`Incremental QALY`/n_ppl_sim,
#   `Incremental cost`=`Incremental cost`/n_ppl_sim  )

ann_df <- all_df %>%
  group_by(start,c_ctb) %>%
  filter(!is.na(test_2nd) & `Incremental QALY`>=0 ) %>%
  summarise(
    min_test_2nd = min(test_2nd), # max_test_2nd = max(test_2nd),
    x_min = `Incremental QALY`[which.min(abs(`Incremental QALY`))], 
    y_min = `Incremental cost`[which.min(abs(`Incremental QALY`))]/scaling_fact,
    x_max = `Incremental QALY`[which.max(test_2nd)] )

# RENDER PLOT
all_df %>%
ggplot(aes(x=`Incremental QALY`, y=`Incremental cost`/1e3)) +
  facet_wrap(~start,scale="free") +
  geom_point(aes(alpha=test_2nd,shape=factor(c_ctb)),size=3) + # shape=factor(c_ctb),
  # colored regions
  geom_ribbon(data=all_df %>% filter(`Incremental QALY`>=0),
        aes(ymin=-Inf,ymax=0,fill=names(fill_cols)[1]),alpha=0.35) + # below y=0
  geom_ribbon(data=all_df %>% filter(`Incremental QALY`>=0),
        aes(ymin=0,ymax=(wtp_thresh/scaling_fact)*`Incremental QALY`,
          fill=names(fill_cols)[2]),alpha=0.35) +
  geom_ribbon(data=all_df %>% filter(`Incremental QALY`>=0),
    aes(ymin=(wtp_thresh/scaling_fact)*`Incremental QALY`,ymax=Inf,
      fill=names(fill_cols)[3]),alpha=0.35) +
  # annotations
  geom_point(data = ann_df,  aes(x=x_min,y=y_min,shape=factor(c_ctb)),
    color="red",size=3, inherit.aes=F,show.legend=F,alpha=1/2) + # stroke = 1.2, shape = 21,
  geom_text( data=ann_df %>% group_by(start) %>% 
            summarise(x_min=min(x_min),y_min=min(y_min),
              x_max=max(x_min),min_test_2nd=min(min_test_2nd)),
    aes(x=x_min+0.2*(`x_max`-`x_min`),y=y_min-5, label=paste0(min_test_2nd,"%")),
      color="red",size=5,hjust=0,inherit.aes = F) +
  # scales
  scale_fill_manual(name="",values=fill_cols ) +
  scale_x_continuous(limits=c(0,NA),expand=expansion(0.02)) + # 
  labs(x="incremental QALY (for 10k ppl)",y="incremental cost (thousand £, for 10k ppl)",
      title="treatment acceptance % → (for + C-Tb test)",shape="C-Tb unit price (£)",
      alpha="2nd C-Tb test\nreturn %",
      caption = "● 2nd C-Tb test return % where uptake same as for QFT.
QFT treatment uptake = 45% = (67% return rate) x (67% treatment acceptance)") +
  theme_bw() + l_plot$standard_theme + 
  theme(plot.caption=element_text(color="red",size=12))
})

# SAVE
if (F) {
  ggsave(file.path("output/full_cea_model", subfolder_name,"cost_effness_plane.png"),
    width=38,height=22,units="cm")
}

  # coord_cartesian(ylim = c(-150,60)) + # scale_y_continuous(limits=c(NA,100))+
  # subtitle = "QFT total uptake=45% (return rate 67%, treatment acceptance 67%)"

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# plot main vars (QALY, ICER, NMB, increm_cost) at HIGHEST cost-effective unit price

  with(list(), {
    
    qaly_min_val <- 1
    start_test2_max <- 98
    df_plot <- all_results_single_incremental_case %>%
        mutate(start=start*100, test_2nd=test_2nd*100) %>%
    filter(`Incremental QALY`>=0) %>%
    group_by(start,test_2nd) %>%
    # there are positive Increm cost values at this level of start,test_2nd
    filter(ICER<=2e4) %>%
    filter(c_ctb %in% max(c_ctb)) %>%
    filter(start<=start_test2_max & test_2nd<=start_test2_max) 
    
    n_col <- length(unique(df_plot$c_ctb))
    sel_cols <- colorRampPalette(c("lightyellow", "darkred"))(n_col)
    # median unit price labels
    med_unit_price <- df_plot %>%
      group_by(c_ctb) %>%
      summarise(start_val=median(start),
              test2nd_val=median(test_2nd),.groups="drop") %>%
      mutate(c_ctb_lab=paste0("£",c_ctb)) 
    
    # QALY labels
    n_row_sel <- 6
    sparse_labels <- df_plot %>% 
      filter(`Incremental QALY`>=qaly_min_val) %>%
      group_by(start) %>%
      mutate(edge_cells = test_2nd %in% min(test_2nd) ,
             edge_cells=edge_cells & round(start) %% n_row_sel==0,
            edge_test2_ind=min(test_2nd[edge_cells]) ) %>%
      ungroup() %>%
      filter( (round(start) %% n_row_sel == 0 & round(test_2nd) %% n_row_sel == 0) | edge_cells ) %>%
      filter(edge_test2_ind+4 < test_2nd | edge_cells) %>%
    rename(NMB=inb) %>%
    pivot_longer(c(`Incremental QALY`,`Incremental cost`,ICER,NMB),
      names_to="sel_var_name",values_to="sel_var") %>%
    mutate(label_sel_var=case_when(
      grepl("QALY",sel_var_name) ~ as.character(round(sel_var,1)),
      grepl("cost",sel_var_name) ~ paste0(round(sel_var/1e3),"k"),
      grepl("ICER",sel_var_name) ~ paste0(round(sel_var/1e3),"k"),
      grepl("NMB",sel_var_name) ~ paste0(round(sel_var/1e3),"k")
      ) ) %>%
      filter(!(grepl("ICER",sel_var_name) & sel_var<0))
    
    # cost saving
    df_plot_cost_save <- df_plot %>% 
      filter(`Incremental cost`<0 & `Incremental QALY`>=qaly_min_val) %>%
      rename(NMB=inb) %>%
      pivot_longer(c(`Incremental QALY`,`Incremental cost`,ICER,NMB),
        names_to="sel_var_name",values_to="sel_var")
    # QALY gain negligible
    df_plot_qaly_neutral <- df_plot %>% 
      filter(`Incremental QALY`<qaly_min_val) %>%
      rename(NMB=inb) %>%
      pivot_longer(c(`Incremental QALY`,`Incremental cost`,ICER,NMB),
        names_to="sel_var_name",values_to="sel_var")
    
    # ln_col_name <- c("final uptake\nsame as QFT"="steelblue")
    point_text_lab <- paste0("● both return and treatment acceptance rate same as for QFT","\n",
                        "━ ━ ━ final uptake same as QFT")
    # subtitle_str <- "values displayed = QALY gain per 10 thousand people (grey area = QALY gain<1)"
    
  # render plot
  p <- df_plot %>%
    filter(`Incremental QALY`>=qaly_min_val) %>%
    rename(NMB=inb) %>%
    pivot_longer(c(`Incremental QALY`,`Incremental cost`,ICER,NMB),
      names_to="sel_var_name",values_to="sel_var") %>%
  ggplot(aes(x=test_2nd,y=start)) + facet_wrap(~sel_var_name) +
    geom_tile(aes(fill=factor(c_ctb)),alpha=2/3) + # color="grey",
    # geom_tile for v small QALY gains
    geom_tile(data=df_plot_qaly_neutral,fill="grey",alpha=2/3) +
    scale_fill_manual(values=sel_cols) +
    # equiv line with QFT
    stat_function(color="blue", # aes(color=names(ln_col_name)),
                fun=function(x) 0.45*1e4/x,
                linetype="dashed", linewidth=2) +
    # cost saving cells
    geom_tile(data=df_plot_cost_save,
      fill=NA,aes(color="cost saving"),linewidth=1/4,alpha=1/2) +
    scale_color_manual(name=NULL,values=c("cost saving"="darkgreen")) + # c(ln_col_name,)
    # point where both start and test_2nd same
    geom_point(x=sqrt(0.45)*100,y=sqrt(0.45)*100,shape=19, # fill="blue",
              alpha=1/2,color="blue",size=5,show.legend=F,inherit.aes=F) +
    # geom_text(x=sqrt(0.45)*100-3,y=sqrt(0.45)*100-3,
    #           label=point_text_lab,size=5,color="blue") + 
    # unit prices
    # geom_text(data=med_unit_price, aes(x=test2nd_val,y=start_val,label=c_ctb_lab),size=7,inherit.aes=F) +
    # labels
    geom_text(data=sparse_labels,aes(label=label_sel_var),size=5) +
    scale_x_continuous(breaks=10:19*5,expand=expansion(0.02)) +
    scale_y_continuous(breaks=10:19*5,expand=expansion(0.02)) +
    labs(y="% accepting treatment if 2nd test positive",
         x="% return for 2nd C-Tb test",
        title="cost effectiveness at maximum cost-effective unit price of C-Tb",
        subtitle=point_text_lab, caption="■ grey area = QALY gain < 1",
        fill="unit price (£)") + 
    theme_bw() + l_plot$standard_theme + 
    theme(plot.subtitle=element_text(size=14,color="blue"),
          plot.caption=element_text(size=14)) # ,color="darkgrey"
  
  if (F) {
    with(list(
      filename=file.path("output/full_cea_model", subfolder_name,"costeff_unitprice_4vars.png")),
      ggsave(filename, width=38,height=22,units="cm")
      )
  }
  p
  } )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# plot affordable unit price at equivalent uptake (lineplot])


with(list(), {
  
  equiv_point_col <- c("● both return and treatment acceptance rate same as QFT"="blue")
  p <- all_results_single_incremental_case %>%
      mutate(start=start*100, test_2nd=test_2nd*100) %>%
      filter(test_2nd>=45 & start>=45) %>%
      group_by(start) %>% 
      filter(abs(test_2nd*start/100-45) %in% min(abs(test_2nd*start/100-45)) ) %>%
      group_by(start,test_2nd) %>% 
      filter(max(`Incremental cost`)>0 & min(`Incremental cost`)<0) %>%
      filter(abs(`Incremental cost`) %in% min(abs(`Incremental cost`))) %>%
      ungroup() %>%
      mutate(first_entr=start %in% min(start),
             first_entr_str=ifelse(first_entr,"increm. cost,\nincrem. QALY:\n",""),
             lab_str=paste0(first_entr_str, "£",round(`Incremental cost`/1e3),"k, ", # "increm cost, QALY: ",
                     round(`Incremental QALY`,1)   ) ) %>% # "increm. QALY:",
ggplot(aes(x=start,y=c_ctb)) + # facet_wrap(~sel_var_name,scale="free_y") +
    geom_point(size=5,alpha=1/3) + # geom_line() + 
    # geom_point(x=67,y=18,aes(color=names(equiv_point_col)),size=5,alpha=1/2) +
    annotate("point",x=67,y=18,color=unname(equiv_point_col), size = 5, alpha = 0.5) +
    # annotate("text",x=67,y=18+1/2,label=names(equiv_point_col), color = unname(equiv_point_col), vjust=0) +
    # scale_color_manual(name="",values = equiv_point_col) +
    geom_text(aes(y=c_ctb+ifelse(round(start) %% 2==0,-(1/2+as.numeric(first_entr)*0.7),0.6),label=lab_str)) +
    scale_y_continuous(limits =c(0,NA),breaks=0:10*2) + #  unique(.data$c_ctb)
    labs(x="% accepting treatment if 2nd test positive",
         y="maximum cost-saving unit price of C-Tb",
        title = "maximum affordable C-Tb unit price at equal uptake level with QFT"   ,
      subtitle=names(equiv_point_col)  ) +
    theme_bw() + l_plot$standard_theme + theme(
      plot.subtitle=element_text(color=equiv_point_col[1],size=15))
 if (F) {
  ggsave(file.path("output/full_cea_model", subfolder_name,"afford_unitprice_lineplot.png"),
    width=38,height=22,units="cm")
  }
   p  
})

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# against no intervention

if (F) {
all_results_single_base_case <- read_csv(
  "output/full_cea_model/results_2025_09_22/all_results_single_base_case.csv")


# create and render plot
with(list(
  all_data=all_results_single_base_case %>%
      select(c_ctb,test_2nd,start,inb,ICER) %>%
      filter(test_2nd>=0.2 & start >=0.4 & start<1) %>%
      filter( (start*10+ 0.5) %% 1 ==0) %>% #  
      pivot_longer(cols=c(inb, ICER),
        names_to="metric", values_to="value") %>%
      mutate(start=start*100,test_2nd=test_2nd*100,
             start=paste0(start,"%"))
      ),{

  summary_df <- all_data %>% 
    group_by(metric,start) %>%
    reframe(min_val=min(value), # ifelse(metric == "ICER", min(value), NA_real_),
            max_val=max(value), # ifelse(metric == "inb", max(value), NA_real_),
            mean_val=mean(value),
    c_ctb_min=unique(c_ctb[which.min(value)]),
    c_ctb_max=unique(c_ctb[which.max(value)]),
    c_ctb_mean=unique(c_ctb[which.min(abs(value-mean(value)))]),
    test_2nd_min=unique(test_2nd[which.min(value)]),
    test_2nd_max=unique(test_2nd[which.max(value)]),
    test_2nd_mean=unique(test_2nd[which.min(abs(value - mean(value)))])
      ) %>% distinct() %>%
  pivot_longer(!c(metric,start),names_to="var_name") %>%
  mutate(
    stat_type=case_when(
            grepl("min",var_name) ~ "min",
            grepl("max",var_name) ~ "max",
            grepl("mean",var_name) ~ "mean" ),
    var_name=case_when(grepl("ctb",var_name) ~ "c_ctb",
                  grepl("test_2nd",var_name) ~ "test_2nd",
                  .default="value") ) %>%
  pivot_wider(names_from="var_name") %>%
  mutate(value_str=paste0(round(value/1e3,1),"k"))
  
  # text labels
  summary_labels <- summary_df %>%
  filter(metric %in% "ICER") %>%
  mutate(
    # Move min values down and right
    vjust = case_when(
      stat_type == "min" ~ 1.25,      # move slightly below the point
      stat_type == "max" ~ -0.2,     # move slightly above the point
      T ~ 1.25    ),                       # center for others
    hjust = case_when(
      stat_type == "min" ~ -0.1,     # move slightly to the right
      stat_type == "max" ~ 1.2,      # move slightly to the left
      T ~ 0.5)   )
  
# render plot
all_data %>%
  filter(grepl("ICER",metric)) %>%
ggplot(aes(x=c_ctb, y=factor(test_2nd))) +
  facet_wrap(~start, scales="free") +
  # ICER tiles
  geom_tile( aes(fill=value), color="white", size=0.3) +
  # data=. %>% filter(metric == "ICER"),
  scale_fill_gradient(low="steelblue",high="white", name="ICER") +
  # border for ICER <= 20 or 30k with legend
  geom_tile(data=. %>% filter(metric %in% "ICER" & value <= 20e3),
            aes(color="ICER ≤ 20k"), # x=start, y=factor(test_2nd), 
            fill=NA, linewidth=1/4, show.legend=T,alpha=1/3) +
  geom_tile(data=. %>% filter(metric %in% "ICER" & value <= 30e3 & value>2e4),
            aes(color="ICER ≤ 30k"),
            fill=NA, linewidth=1/4, show.legend=T,alpha=1/3) +
  # min, max, mean
    geom_point(data=summary_df %>% filter(metric %in% "ICER"), 
      aes(shape=stat_type),color="black",size=4,alpha=2/3) +
    # Labels showing the values
    geom_text(data=summary_labels %>% filter(metric %in% "ICER"),
              aes(label=value_str,vjust=vjust,hjust=hjust),size=6,color="black") +
    # Shape legend
  scale_shape_manual(values=c(min=17, max=15, mean=16), name="") +
  scale_color_manual(name="ICER threshold",
    values=c("ICER ≤ 20k"="blue","ICER ≤ 30k"="darkgreen")) +
  scale_x_continuous(expand=expansion(0.03)) + # breaks=seq.default(0.45,1,0.05)*100,
  scale_y_discrete(breaks=show_every_nth(n=10),expand=expansion(0.03)) + # 
  labs(x="C-Tb unit price (£)",y="% return for 2nd test",fill="ICER",
      title="C-Tb ICER against no intervention at different treatment uptake levels") +
  theme_bw() + l_plot$standard_theme
})

if (F) {
  ggsave("output/full_cea_model/results_2025_09_22/CTb_ICER_no_interv.png",
    width=38,height=22,units="cm")
}

}


### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# CTb and QFT cascade params set to the same values
# (2nd test return, treatm acceptance)

all_results_single_incremental_case <- read_csv(
        "output/full_cea_model/results_2025_10_10_matched_QFT/all_results_single_incremental_case.csv")

with(list(), {

  fill_cols <- c(
    "QALY loss"="darkgrey", # 1
    "QALY same,\ncost higher"="red",  # 
    "QALY same,\ncost same"="orange", # 3
    "QALY same,\ncost lower"="lightblue",
    "QALY gain,\nICER>£20k"="pink",      # 5
    "QALY gain,\nICER≤£20k"="steelblue",
    "QALY gain,\ncost saving"="lightgreen") # 7
  
  # strings, settings
  sel_var <- c("NMB_label","QALY_label","ICER_label")[1]
  sel_var_file <- gsub("_label","",sel_var)
  sel_var_string <- paste0("values displayed = ",ifelse(grepl("NMB",sel_var),
                      "net monetary benefit (£, per capita)",
                      gsub("_label","",sel_var)) )
  sel_var_string <- paste0(sel_var_string, ifelse(grepl("QALY",sel_var_string)," gains (per capita)",""))
  # QFT_equiv_string <- "treatment uptake\n same as QFT (45%)"
  qaly_pps_thr <- 1e-4
  caption_string <- paste0("QALY gain/loss threshold=",
    qaly_pps_thr,", increm. cost gain/loss threshold=£0.1 (per capita)")
  n_ppl_sim <- 1e4
  sel_treatm_acc_vals <- c(50,55,60, 70,80,90)
  qft_uptake_pct <- 45
  
  incr_cost_thr <- 0.1
  return_2nd_threshold <- (qft_uptake_pct-4)/max(sel_treatm_acc_vals)
  wtp_val <- 2e4
  n_disp_row <- 3
  
  # create dataframe
  all_data <- all_results_single_incremental_case %>%
      mutate(start=start*100, test_2nd=test_2nd*100) %>%
      filter( round(start) %in% sel_treatm_acc_vals ) %>%
    group_by(start) %>%
    filter( test_2nd/100 >= return_2nd_threshold ) %>%
    mutate(start=paste0(start,"%"),
      label_text=case_when(
        # qaly loss
        `Incremental QALY`/n_ppl_sim < -qaly_pps_thr ~ names(fill_cols)[1], # -qaly_pps_thr
        # qaly same, cost higher
        `Incremental cost`/n_ppl_sim > incr_cost_thr & 
              abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[2],
        # qaly same, cost same
        abs(`Incremental cost`/n_ppl_sim) < incr_cost_thr &
          abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[3],
        # QALY SAME, cost lower
        abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr &  #
        `Incremental cost`/n_ppl_sim < -incr_cost_thr ~ names(fill_cols)[4],
        # QALY gain, not cost eff
        ICER > wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
          `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[5],
        # qaly gain, cost effective, positive cost
        ICER > 0 & ICER <= wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
              `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[6],
        # qaly gain, net cost saving
        `Incremental cost`/n_ppl_sim < incr_cost_thr & 
          `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[7] ) )
  levels(all_data$label_text) <- names(fill_cols)

# PLOT
p <- all_data %>%
  group_by(start,c_ctb) %>%
  mutate(
    row_num_thr = label_text %in% names(fill_cols)[c(3:4,6:7)],
    n_rows = sum(row_num_thr),
    row_id = if_else(row_num_thr, cumsum(row_num_thr), NA_integer_), 
    label_flag = ifelse(n_rows>=4,(row_id-1) %% n_disp_row == 0 ,T) ) %>% # round(n_rows/5)
  ungroup() %>%
  mutate(
    label_flag=ifelse(is.na(row_id),F,label_flag),
    QALY_label=case_when(`Incremental QALY`/n_ppl_sim > qaly_pps_thr & label_flag ~ 
                           paste0(signif((`Incremental QALY`/n_ppl_sim)*n_ppl_sim,2), "e-4"),
                         T ~ ""),
    NMB_label=case_when( inb>=0 & label_flag ~ 
                           paste0("£",round(inb/n_ppl_sim,1)), T ~ "")   ) %>%
ggplot(aes(x=c_ctb, y=test_2nd)) +
  facet_wrap(~start,scale="free_y") +
  geom_tile(aes(fill=label_text), alpha=1/2, color="white", linewidth=0.3) +
  scale_fill_manual(values=fill_cols) +
  # scale_linetype_manual(name="",values=setNames("dashed", QFT_equiv_string) ) +
  # LABELS
  geom_text(aes(label = .data[[sel_var]])) + 
  scale_x_continuous(breaks=unique(.data$c_ctb),expand=expansion(0.03)) +
  scale_y_continuous(expand=expansion(0.01)) +
  labs(x="C-Tb unit cost", y="% return for 2nd C-Tb test",fill="",
      title="ICER: C-Tb vs QFT (→ % treatment uptake for + C-Tb test)",
      subtitle=sel_var_string,
      caption=caption_string  ) +
  theme_bw() + l_plot$standard_theme +
  theme(plot.caption=element_text(color="red",size=12),
          legend.key.height=unit(1.5,"lines"),
          legend.text = element_text(margin=margin(t=3, b=3))  )
print(p)

# SAVE
if (F) {
  filename <- paste0("output/full_cea_model/results_2025_10_10_matched_QFT/increm_ICER_plane_vs_QFT_",
    sel_var_file,"_thresholds.png")
  ggsave(filename, width=38,height=22,units="cm")
}

} )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# same from full simulations (results are same)
# when cascade parameters covary

if (F) {
all_results_single_incremental_case_vary <- read_csv(
      paste0("output/full_cea_model/",
      "results_2025_10_22_covary_QFT/", 
      "all_results_single_incremental_case_vary.csv"))

# INCREM COST & QALY: compare fixed and co-varying parameters
bind_rows(
  all_results_single_incremental_case_fixed %>% mutate(type="QFT fixed"),
  all_results_single_incremental_case_vary %>% mutate(type="QFT co-vary") ) %>%
  filter(test_2nd>=0.45 & c_ctb<=20) %>%
  select(c(test_2nd,start,c_ctb,`Incremental cost`,`Incremental QALY`,type)) %>%
  pivot_longer(c(`Incremental cost`,`Incremental QALY`),names_to = "variable") %>%
  mutate(variable=ifelse(grepl("cost",variable),
    "increm. cost\n(thousand £)","Incremental QALY")) %>%
ggplot(aes(x=test_2nd*100,y=value/ifelse(grepl("cost",variable),1e3,1) )) + 
  facet_grid(variable~c_ctb,scale="free_y") +
  geom_line(aes(color=type,alpha=start*100,group=interaction(type,start) )) +
  labs(x="return rate (%)",y="incremental QALY / cost (thousand £)",
    alpha="% accept treatment",color="cascade params")  +
  scale_color_manual(values=rev(scales::hue_pal()(2))) +
  theme_bw() + l_plot$standard_theme + theme(legend.position="top")
# SAVE
  if (F) {
  paste0("output/full_cea_model/comparison_fixed_matched_pars.png") %>% 
    ggsave(width=35,height=22,units="cm")
  }

}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# NMB at equivalent unit prices
# with(list(), {
#   
#     df_plot <- all_results_single_incremental_case %>%
#       mutate(start=start*100, test_2nd=test_2nd*100) %>%
#   filter(`Incremental QALY`>=0) %>%
#   group_by(start,test_2nd) %>%
#   # there are positive Increm cost values at this level of start,test_2nd
#   filter(ICER<=2e4) %>%
#   filter(c_ctb %in% max(c_ctb)) %>% 
#   filter(start<=95 & test_2nd<=95) 
#   # %>% mutate(ICER=ifelse(ICER<0,NA,ICER))
#     
#   n_col <- length(unique(df_plot$c_ctb))
#   sel_cols <- colorRampPalette(c("lightyellow", "darkred"))(n_col)
#   
#   ln_col_name <- c("final uptake\nsame as QFT"="steelblue")
#   point_text_lab <- "return and treatment\nacceptance rate\nsame as QFT"
#   fill_leg <- "maximum\naffordable\nunit price (£)"
#   n_ppl_sim <- 1e4
#   
#   df_labels <- df_plot  %>%
#     group_by(test_2nd) %>%
#     mutate(edge_cells = abs(start*test_2nd/100-45) %in% min(abs(start*test_2nd/100-45)),
#             edge_cells=edge_cells & test_2nd %% 4==0,
#               near_edge = abs(start * test_2nd / 100 - 45) < 3  ) %>%
#     filter( (round(start) %% 4 == 0 & round(test_2nd) %% 4 == 0 & !near_edge) | edge_cells )
#   
# # render plot
# p <- df_plot %>%
# ggplot(aes(x=start,y=test_2nd,fill=factor(c_ctb))) + 
#   geom_tile(alpha=2/3,color="grey") +
#   geom_tile(data=df_plot %>% filter(ICER<0),fill=NA,aes(color="cost saving"),linewidth=1/2) +
#   scale_fill_manual(values=sel_cols) +
#   stat_function(aes(color=names(ln_col_name)),
#               fun=function(x) 0.45*1e4/x,alpha=2/3,
#               linetype="dashed", linewidth=2) +
#   geom_point(x=sqrt(0.45)*100,y=sqrt(0.45)*100,shape=19, # fill="blue",
#             alpha=1/2,color="blue",size=5,show.legend=F,inherit.aes=F) +
#   geom_text(x=sqrt(0.45)*100-3,y=sqrt(0.45)*100-3,
#             label=point_text_lab,size=5,color="blue") + 
#   geom_text(data = df_labels, aes(label=round(inb/n_ppl_sim,1)),size=7) +
#   scale_x_continuous(breaks=10:19*5,expand=expansion(0.02)) +
#   scale_y_continuous(breaks=10:19*5,expand=expansion(0.02)) +
#   scale_color_manual(name=NULL,values=c(ln_col_name,"cost saving"="darkgreen")) +
#   labs(x="% accepting treatment if 2nd test positive",
#        y="% return for 2nd C-Tb test",
#       color="",subtitle="values shown = net monetary benefit (£, per capita)",
#       fill=fill_leg) + # subtitle=sel_var_string, caption=caption_string
#   theme_bw() + l_plot$standard_theme
# 
# if (F) {
#   ggsave(paste0("output/full_cea_model/results_2025_10_22_fixed_QFT/unitprice_NMB_crossover.png"),
#     width=38,height=22,units="cm")
# }
# p
# } )

# ICER_k=ifelse(abs(ICER/1e3)>100,round(ICER/1e3),round(ICER/1e3,1)),
    # ICER_label=case_when(ICER<0 & `Incremental QALY`>0 ~ "",
    #             ICER>=0 & ICER<=2e4 & `Incremental QALY`>=0 & label_flag ~ 
    #               paste0("£",as.character(ICER_k),"k") ),

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# plot net monetary benefit
#
#
#
  # geom_abline(intercept=0,slope=20) + geom_hline(yintercept=0) + # ,color="darkgrey"
  # geom_rect(aes(xmin=-Inf,xmax=0,ymin=0,ymax=Inf,
  #           fill="QALY loss,\nhigher cost"),alpha=0.35,inherit.aes=F) +
  # geom_rect(aes(xmin=-Inf,xmax=0,ymin=-Inf,ymax=0,
  #           fill="QALY loss,\nlower cost"),alpha=0.35,inherit.aes=F) +
  # 
  # scale_shape_manual(values=c("8"=15,"9"=16,"10"=17,"11"=18,"12"=19)) +
  # geom_point(  data = ann_df, aes(x=x_max,y=y_max),
  #   color = "red",fill=NA, size=4, stroke = 1.2, shape = 21,
  #   inherit.aes=F) +
  # geom_text(data=ann_df,
  #   aes(x=x_max-0.15*(`x_max`-`x_min`),y=y_max-15,
  #     label = paste0(max_test_2nd,"%")),
  #   color="red", size=5, hjust=0,inherit.aes=F) +
  # geom_segment(  data = ann_df,
  #   aes(x=x_min+0.1,xend=x_min,y=y_min-3,yend=y_min),
  #   color="red", arrow=arrow(length=unit(0.08, "cm")),
  #   inherit.aes=F) +
    # geom_segment(  data = ann_df,
  #   aes(x=x_max-0.1,xend=x_max,y=y_max-3,yend=y_max),
  #   color="red",arrow=arrow(length=unit(0.08,"cm")),
  #   inherit.aes=F) +

  # label_text=case_when(
  #       ICER < 0 & `Incremental cost` > 0 & `Incremental QALY` < 0 ~ names(fill_cols)[1],
  #       ICER > 0 & `Incremental cost` < 0 & `Incremental QALY` < 0 ~ names(fill_cols)[2],
  #       ICER > 2e4 & `Incremental cost` > 0 & `Incremental QALY` > 0 ~ names(fill_cols)[3],
  #       ICER > 0 & ICER <= 2e4 & `Incremental cost` > 0 & `Incremental QALY` > 0 ~ names(fill_cols)[4],
  #       ICER < 0 & `Incremental cost` < 0 & `Incremental QALY` > 0 ~ names(fill_cols)[5]  ) 
  # levels(all_data$label_text) <- names(fill_cols)
  # 
  # fill_cols <- c(
  #   "QALY loss,\nhigher cost"="lightgrey",
  #   "QALY loss,\nlower cost"="darkgrey",
  #   "QALY gain,\nNOT cost effective"="pink",
  #   "QALY gain,\ncost effective"="steelblue",
  #   "QALY gain,\ncost SAVING"="blue")
  # create joined dataframe

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# geom_tile(data=. %>% filter( ICER_baseline<2e4),
  #           aes(color="≤20k"),fill=NA,
  #           linewidth=1/2, show.legend=T,alpha=1/3) +
  # scale_color_manual(name="C-Tb baseline\n ICER",
  #                    values=c("≤20k"="darkgreen","≤30k"="orange")) +

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# at a given TPT acceptance rate and unit price
# all_results_single_incremental_case %>% 
#   filter(start==0.85 & c_ctb==10) %>%
#   select(test_2nd,`Incremental cost`,`Sims under 20k(%)`,`Incremental QALY`,ICER) %>%
#   mutate(ICER=ifelse(abs(ICER)>5e4,NA,ICER)) %>%
#   pivot_longer(!test_2nd) %>%
#   # filter(abs(value)<1e5) %>%
# ggplot(aes(x=test_2nd,y=value)) + 
#   facet_wrap(~name,scale="free_y") +
#   geom_line() + geom_point() +
#   geom_hline(yintercept = 0,color="red",linewidth=1/3) +
#   theme_bw() + l_plot$standard_theme

 # increm_cost_k_round=round(`Incremental cost`/1e3),
 # ICER_k=ifelse(abs(ICER/1e3)>100,round(ICER/1e3),round(ICER/1e3,1)),
 # ICER_label=case_when(ICER<0 & `Incremental QALY`>0 ~ "",
#            ICER>0 & `Incremental QALY`>0 ~ paste0("£",as.character(ICER_k),"k") ),
#
#
# left_join(
#   all_results_single_incremental_case,
#   all_results_single_base_case %>% 
#     select(c_ctb,test_2nd,start,ICER) %>% rename(ICER_baseline=ICER)  ) 

