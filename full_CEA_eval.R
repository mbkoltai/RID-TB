# full CEA evaluation
simple_cea_flag=F
source("functions/cea_functions.R")

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# for a range of CTb unit prices

# PLOT
library(ggnewscale)  # for multiple fill scales

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# against no intervention

if (F) {
all_results_single_base_case <- read_csv(
  "output/juan_cea_model/results_2025_09_22/all_results_single_base_case.csv")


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
  ggsave("output/juan_cea_model/results_2025_09_22/CTb_ICER_no_interv.png",
    width=38,height=22,units="cm")
}


}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###

# C-Tb compared to QFT

all_results_single_incremental_case <- read_csv(
  "output/juan_cea_model/results_2025_10_10_fixed_QFT/all_results_single_incremental_case.csv")

# REL.SHIP btwn inb and ICER
if (F) {
with(
  subset(all_results_single_incremental_case,
         ICER >= quantile(ICER, 0.025) & ICER <= quantile(ICER, 0.975) &
         inb  >= quantile(inb, 0.025) & inb  <= quantile(inb, 0.975)),{
  plot(ICER, inb)
     abline(h=0, col="red")  # horizontal line at y=0
    abline(v=0, col="red")  # vertical line at x=0
})
}

### ### ### ### ### ### ### ### ### ### ### ### ### 
# PLOT heatmap of ICERs/cost. eff regions
# x: CTb cost, y: % return for 2nd test, fill: cost effectiveness

with(list(), {

  fill_cols <- c(
    "QALY loss"="darkgrey", # 1
    "QALY same,\ncost higher"="red",  # 2
    "QALY same,\ncost same"="orange", # 3
    "QALY same,\ncost lower"="lightblue", # 4
    "QALY gain,\nICER>£20k"="pink",      # 5
    "QALY gain,\nICER≤£20k"="steelblue", # 6
    "QALY gain,\ncost saving"="lightgreen") # 7
  
  # strings, settings
  sel_var_file <- gsub("_label","",sel_var)
  sel_var <- c("NMB_label","QALY_label","ICER_label")[3]
  sel_var_string <- paste0(  "values displayed = ",
  if (grepl("NMB", sel_var)) {  "net monetary benefit (£, per capita)"
  } else { gsub("_label", "", sel_var)   },
  if (grepl("QALY", sel_var)) " gains (per 10k ppl)" else "",
  if (grepl("ICER", sel_var)) " (thousand £)" else "")
  qaly_thr <- 1e-5
  incr_cost_thr <- 0.01
  QFT_equiv_string <- "treatment uptake\n same as QFT (45%)"
  caption_string <- paste0("QFT treatment uptake = 45% = (67% return rate) x (67% treatment acceptance)\n",
        "QALY gain/loss threshold=",qaly_thr,
        ", increm. cost gain/loss threshold=£",incr_cost_thr," (per capita)")
  n_ppl_sim <- 1e4
  sel_treatm_acc_vals <- c(48,50,55,60,67,75)
  qft_uptake_pct <- 45
  
  
  return_2nd_threshold <- (qft_uptake_pct-2)/max(sel_treatm_acc_vals)
  wtp_val <- 2e4
  n_disp_row <- 5
  
  # create dataframe
  all_data <- all_results_single_incremental_case %>%
      mutate(start=start*100, test_2nd=test_2nd*100) %>%
      filter( round(start) %in% sel_treatm_acc_vals ) %>%
    group_by(start) %>%
    filter( test_2nd/100 >= return_2nd_threshold ) %>%
    mutate(start=paste0(start,"%"),
      label_text=case_when(
        # qaly loss
        `Incremental QALY`/n_ppl_sim < -qaly_thr ~ names(fill_cols)[1], # -qaly_thr
        # qaly same, cost higher
        `Incremental cost`/n_ppl_sim > incr_cost_thr & 
              abs(`Incremental QALY`/n_ppl_sim) < qaly_thr ~ names(fill_cols)[2],
        # qaly same, cost same
        abs(`Incremental cost`/n_ppl_sim) < incr_cost_thr &
          abs(`Incremental QALY`/n_ppl_sim) < qaly_thr ~ names(fill_cols)[3],
        # QALY SAME, cost lower
        abs(`Incremental QALY`/n_ppl_sim) < qaly_thr &  #
        `Incremental cost`/n_ppl_sim < -incr_cost_thr ~ names(fill_cols)[4],
        # QALY gain, not cost eff
        ICER > wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
          `Incremental QALY`/n_ppl_sim > qaly_thr ~ names(fill_cols)[5],
        # qaly gain, cost effective, positive cost
        ICER > 0 & ICER <= wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
              `Incremental QALY`/n_ppl_sim > qaly_thr ~ names(fill_cols)[6],
        # qaly gain, net cost saving
        `Incremental cost`/n_ppl_sim < incr_cost_thr & 
          `Incremental QALY`/n_ppl_sim > qaly_thr ~ names(fill_cols)[7] )
      )
  levels(all_data$label_text) <- names(fill_cols)

  df_equiv_uptake <- all_data %>%
    mutate(start_num=as.numeric(gsub("%","",start))) %>%
    group_by(start) %>%
    filter(abs(start_num*test_2nd/100-qft_uptake_pct) %in% 
             min(abs(start_num*test_2nd/100-qft_uptake_pct)))
  
# PLOT
p <- all_data %>%
  group_by(start,c_ctb) %>%
  mutate(
    row_num_thr = label_text %in% names(fill_cols)[6:7], # c(4,6:7)
    n_rows = sum(row_num_thr),
    row_id = if_else(row_num_thr, cumsum(row_num_thr), NA_integer_), 
    label_flag = ifelse(n_rows>1,(row_id-1) %% n_disp_row == 0 ,T) ) %>% # round(n_rows/5)
  ungroup() %>%
  mutate(
    label_flag=ifelse(is.na(row_id),F,label_flag),
    ICER_k=ifelse(abs(ICER/1e3)>100,round(ICER/1e3),round(ICER/1e3,1)),
    ICER_label=case_when(ICER<0 & `Incremental QALY`>0 ~ "",
                ICER>=0 & ICER<=2e4 & `Incremental QALY`>=0 & label_flag ~
                  paste0(as.character(ICER_k),"k") ),
    QALY_label=case_when(`Incremental QALY`/n_ppl_sim > qaly_thr & label_flag ~ 
                          as.character(signif(`Incremental QALY`,2)),
                           # paste0(signif((`Incremental QALY`/n_ppl_sim)*n_ppl_sim,2), "e-4"),
                         T ~ ""),
    NMB_label=case_when( inb>=0 & label_flag ~ 
                           paste0("£",round(inb/n_ppl_sim,1)), T ~ "")   ) %>%
ggplot(aes(x=c_ctb, y=test_2nd)) +
  facet_wrap(~start,scale="free_y") +
  geom_tile(aes(fill=label_text), alpha=1/2, color="white", linewidth=0.3) +
  scale_fill_manual(values=fill_cols) +
  geom_hline(data=df_equiv_uptake,
        aes(yintercept=test_2nd,linetype=QFT_equiv_string),linewidth=1) + # ,color="red" ,color="red"
  scale_linetype_manual(name="",values=setNames("dashed", QFT_equiv_string) ) +
  # LABELS
  geom_text(aes(label = .data[[sel_var]])) + 
  scale_x_continuous(breaks=unique(all_results_single_incremental_case$c_ctb),expand=expansion(0.03)) +
  scale_y_continuous(expand=expansion(0.01)) +
  labs(x="C-Tb unit cost", y="% return for 2nd C-Tb test",fill="",
      title="ICER: C-Tb vs QFT (→ % treatment uptake for + C-Tb test)",
      subtitle=sel_var_string,
      caption=caption_string  ) +
  theme_bw() + l_plot$standard_theme +
  theme(plot.caption=element_text(size=12), # color="red",
          legend.key.height=unit(1.5,"lines"),
          legend.text = element_text(margin=margin(t=3, b=3))  )
print(p)

# SAVE
if (T) {
  filename <- paste0(
    "output/juan_cea_model/results_2025_10_10_fixed_QFT/increm_ICER_plane_vs_QFT_",
    sel_var_file,"_thresholds.png")
  ggsave(filename, width=38,height=22,units="cm")
}

} )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# plot unit price at crossover point when cascade params equivalent

with(list(), {
  df_plot <- all_results_single_incremental_case %>%
      mutate(start=start*100, test_2nd=test_2nd*100) %>%
  filter(`Incremental QALY`>=0) %>%
  group_by(start,test_2nd) %>%
  # there are positive Increm cost values at this level of start,test_2nd
  filter(ICER<=2e4) %>%
  filter(c_ctb %in% max(c_ctb)) %>% 
  filter(start<=95 & test_2nd<=95) 
  
  n_col <- length(unique(df_plot$c_ctb))
  sel_cols <- colorRampPalette(c("lightyellow", "darkred"))(n_col)
  # labels
  labels_df <- df_plot %>%
    filter(start <= 95, test_2nd <= 95) %>%
    group_by(c_ctb) %>%
    summarise(x=median(start),
        y=median(test_2nd),.groups="drop") %>%
    mutate(c_ctb_lab=paste0("£",c_ctb)) 
  
  ln_col_name <- c("final uptake\nsame as QFT"="steelblue")
  point_text_lab <- "return and treatment\nacceptance rate\nsame as QFT"

# render plot
p <- df_plot %>%
ggplot(aes(x=start,y=test_2nd,fill=factor(c_ctb))) + 
  geom_tile(color="grey",alpha=2/3) +
  geom_tile(data=df_plot %>% filter(ICER<0),fill=NA,aes(color="cost saving"),linewidth=1/2) +
  scale_fill_manual(values=sel_cols) +
  # equiv line with QFT
  stat_function(aes(color=names(ln_col_name)),
              fun=function(x) 0.45*1e4/x,
              linetype="dashed", linewidth=2) +
  scale_color_manual(name=NULL,values=c(ln_col_name,"cost saving"="darkgreen")) +
  # point where both start and test_2nd same
  geom_point(x=sqrt(0.45)*100,y=sqrt(0.45)*100,shape=19, # fill="blue",
            alpha=1/2,color="blue",size=5,show.legend=F,inherit.aes=F) +
  geom_text(x=sqrt(0.45)*100-3,y=sqrt(0.45)*100-3,
            label=point_text_lab,size=5,color="blue") + 
  # unit prices
  geom_text(data=labels_df, aes(x=x,y=y,label=c_ctb_lab),size=7,inherit.aes=F) + # ,fontface="bold"
  scale_x_continuous(breaks=10:19*5,expand=expansion(0.02)) +
  scale_y_continuous(breaks=10:19*5,expand=expansion(0.02)) +
  labs(x="% accepting treatment if 2nd test positive",
       y="% return for 2nd C-Tb test",
      title="maximum affordable unit price of C-Tb",
      fill="unit price (£)") + # subtitle=sel_var_string, caption=caption_string
  theme_bw() + l_plot$standard_theme

if (F) {
  ggsave(paste0("output/juan_cea_model/results_2025_10_10_fixed_QFT/unitprice_crossover.png"),
    width=38,height=22,units="cm")
}
p
} )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 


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
        aes(ymin=0,ymax=(wtp_thresh/scaling_fact)*`Incremental QALY`,fill=names(fill_cols)[2]),alpha=0.35) +
  geom_ribbon(data=all_df %>% filter(`Incremental QALY`>=0),
    aes(ymin=(wtp_thresh/scaling_fact)*`Incremental QALY`,ymax=Inf,fill=names(fill_cols)[3]),alpha=0.35) +
  # annotations
  geom_point(data = ann_df,  aes(x=x_min,y=y_min,shape=factor(c_ctb)),
    color="red",size=3, inherit.aes=F,show.legend=F,alpha=1/2) + # stroke = 1.2, shape = 21,
  geom_text( data=ann_df %>% group_by(start) %>% 
            summarise(x_min=min(x_min),y_min=min(y_min),
              x_max=max(x_min),min_test_2nd=min(min_test_2nd)),
    aes(x=x_min+0.2*(`x_max`-`x_min`),y=y_min-5, label=paste0(min_test_2nd,"%")),
      color="red",size=5,hjust=0,inherit.aes = F) +
  # scales
  scale_fill_manual(name="",
    values=fill_cols ) +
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
  ggsave("output/juan_cea_model/results_2025_10_10_fixed_QFT/cost_effness_plane.png",
    width=38,height=22,units="cm")
}

  # coord_cartesian(ylim = c(-150,60)) + # scale_y_continuous(limits=c(NA,100))+
  # subtitle = "QFT total uptake=45% (return rate 67%, treatment acceptance 67%)"

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# CTb and QFT cascade params set to the same values
# (2nd test return, treatm acceptance)

all_results_single_incremental_case <- read_csv(
        "output/juan_cea_model/results_2025_10_10_matched_QFT/all_results_single_incremental_case.csv")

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
  qaly_thr <- 1e-4
  caption_string <- paste0("QALY gain/loss threshold=",qaly_thr,", increm. cost gain/loss threshold=£0.1 (per capita)")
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
        `Incremental QALY`/n_ppl_sim < -qaly_thr ~ names(fill_cols)[1], # -qaly_thr
        # qaly same, cost higher
        `Incremental cost`/n_ppl_sim > incr_cost_thr & 
              abs(`Incremental QALY`/n_ppl_sim) < qaly_thr ~ names(fill_cols)[2],
        # qaly same, cost same
        abs(`Incremental cost`/n_ppl_sim) < incr_cost_thr &
          abs(`Incremental QALY`/n_ppl_sim) < qaly_thr ~ names(fill_cols)[3],
        # QALY SAME, cost lower
        abs(`Incremental QALY`/n_ppl_sim) < qaly_thr &  #
        `Incremental cost`/n_ppl_sim < -incr_cost_thr ~ names(fill_cols)[4],
        # QALY gain, not cost eff
        ICER > wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
          `Incremental QALY`/n_ppl_sim > qaly_thr ~ names(fill_cols)[5],
        # qaly gain, cost effective, positive cost
        ICER > 0 & ICER <= wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
              `Incremental QALY`/n_ppl_sim > qaly_thr ~ names(fill_cols)[6],
        # qaly gain, net cost saving
        `Incremental cost`/n_ppl_sim < incr_cost_thr & 
          `Incremental QALY`/n_ppl_sim > qaly_thr ~ names(fill_cols)[7] )
      )
  levels(all_data$label_text) <- names(fill_cols)

  df_equiv_uptake <- all_data %>%
    mutate(start_num=as.numeric(gsub("%","",start))) %>%
    group_by(start) %>%
    filter(abs(start_num*test_2nd/100-qft_uptake_pct) %in% 
             min(abs(start_num*test_2nd/100-qft_uptake_pct)))
  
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
    QALY_label=case_when(`Incremental QALY`/n_ppl_sim > qaly_thr & label_flag ~ 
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
  scale_x_continuous(breaks=unique(all_results_single_incremental_case$c_ctb),expand=expansion(0.03)) +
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
  filename <- paste0("output/juan_cea_model/results_2025_10_10_matched_QFT/increm_ICER_plane_vs_QFT_",
    sel_var_file,"_thresholds.png")
  ggsave(filename, width=38,height=22,units="cm")
}

} )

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
