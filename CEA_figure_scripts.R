# full CEA evaluation
simple_cea_flag=F
source("functions/cea_functions.R")

# github repo of the script below: https://github.com/mbkoltai/RID-TB/
#
# repo of the underlying CEA model: https://github.com/juanvesga/cTB_cea_UK2026
# (there was a major update of this model in early 2026, 
#   the previous version is at https://github.com/juanvesga/cTB_cea_UK)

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


### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###  
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###  
# MAIN ANALYSIS
# cascade parameters fixed for QFT, varying for C-Tb

subfolder_name <- c("QFT_fixed_CTb_vary", # "Re_cTB",
  "QFT_fixed_CTb_vary/uptakeval0.45incr0.02_pricemin6max26incr2/",
  "QFT_fixed_CTb_vary/uptakeval0.45incr0.02_pricemin6max26incr2_ctb_high_sensit",
  "QFT_fixed_CTb_vary/uptakeval0.45incr0.02_pricemin6max26incr2_negretrate0.5",
  "QFT_fixed_CTb_vary/uptakeval0.45incr0.02_pricemin6max26incr2_negretrate0")[5]
file_name <- c("all_results_single_incremental_case_qft64.csv",
               "all_results_single_incremental_case.csv")[2]
file_path <- file.path( "files_for_figs", subfolder_name, file_name)
all_results_single_incremental_case <- read_csv(file_path)
attr(all_results_single_incremental_case, "source_file") <- file_path

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# REL.SHIP btwn inb and ICER

if (F) {
with(
  subset(all_results_single_incremental_case,
         ICER >= quantile(ICER, 0.025) & ICER <= quantile(ICER, 0.975) &
         inb  >= quantile(inb, 0.025) & inb  <= quantile(inb, 0.975)),{
  plot(ICER/1e3, inb/1e3)
     abline(h=0, col="red")  # horizontal line at y=0
    abline(v=0, col="red")  }) # vertical line at x=0
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# PLOT DISCRETE heatmap of ICERs/cost. eff regions
# columns: unit price
# rows: metrics (NMB, cost, QALY, ICER)
# x: % return for 2nd test, y: % accept, fill: cost effectiveness
# ALL vars on one plot

local({

  save_flag <- T
  all_sel_var_names <- paste0(c("NMB","increm_cost","QALY","ICER"),"_label")
  final_row_names <- c("NMB","increm. cost","increm. QALY","ICER")
  
  safe_min <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) NA_real_ else min(x)
}
  
  qft_uptake_pct <- with(all_results_single_incremental_case,min(start))
  axes_breaks <- seq.default(qft_uptake_pct*100,100,by=10)
  axes_lim <- c(qft_uptake_pct*100-1,100)
  
  # we shld only look at cases where uptake is same or higher as for QFT, ie there are QALY gains
  # all_results_single_incremental_case <- all_results_single_incremental_case %>%
  #   filter(`Incremental QALY`>=0)


  fill_cols <- c(
    "QALY loss"="snow", # 1
    "QALY same,\ncost higher"="pink",  # 2
    "QALY same,\ncost same"="black", # 3
    "QALY same,\ncost lower"="lightblue", # 4
    "QALY gain,\nICER>£20k"="red",      # 5
    "QALY gain,\nICER≤£20k"="lightgreen", # 6
    "QALY gain,\ncost saving"="steelblue") # 7
  
  # unit prices to show
  sel_price_vals <- unique(all_results_single_incremental_case$c_ctb)[c(1,3,5,7)+4]
  
  # strings, settings
  qaly_pps_thr <- 5e-5
  incr_cost_thr <- 0.1
  n_ppl_sim <- 1e4 # sel_treatm_acc_vals <- c(48,50,55,60,67,75)
  wtp_val <- 2e4
  # every nth value overlaid on plot
  n_disp_row <- 5
  
  
  
  # title_str <- paste0(sel_var_string, ": C-Tb vs QFT")
  subtitle_str <- paste0("━━ final uptake same as QFT (",qft_uptake_pct*100,"%). ",
                         "● both return (",round(sqrt(qft_uptake_pct)*100,1),
                          "%) and treatment acceptance (",
                          round(sqrt(qft_uptake_pct)*100,1),"%) same as for QFT")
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
              (round(start_num) %% n_disp_row==0) & 
              (round(test_2nd) %% n_disp_row == 0) & 
              test_2nd<axes_lim[2] & start_num<axes_lim[2]  ) %>%
    group_by(start_num) %>%
    mutate(label_min_qaly=safe_min(`Incremental QALY`[`Incremental QALY`>0]),
            label_min_qaly=`Incremental QALY`==label_min_qaly & 
              (round(start_num) %% n_disp_row == 0) & 
              start_num<axes_lim[2] & start_num>(axes_lim[1]+4) & 
              label_text %in% names(fill_cols)[2:4],
              # label_min_qaly_ind=min(test_2nd[label_min_qaly]),
              label_min_qaly_ind = safe_min(test_2nd[label_min_qaly]),
              # label_flag_min_ind=min(test_2nd[label_flag])    
              label_flag_min_ind=safe_min(test_2nd[label_flag])
      ) %>%
    ungroup() %>%
    mutate(sparse_flag=(test_2nd == label_flag_min_ind) & 
          abs(test_2nd-label_min_qaly_ind)<5,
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
# View(all_data %>% filter(`Incremental QALY`>0 & ICER<2e4) )

df_plot <- all_data %>%
    filter( (start_num >= axes_lim[1] & start_num <= axes_lim[2]) & 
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
      sel_var_name=case_when(
        grepl("cost",sel_var_name) ~ "increm. cost",
        grepl("QALY",sel_var_name) ~ "increm. QALY",
        .default = sel_var_name),
      sel_var_name=factor(gsub("_label","",sel_var_name),
                          levels=final_row_names ) )
      # gsub("_label","",all_sel_var_names)  
# View(df_plot)

# PLOT
p <- df_plot %>%
ggplot(aes(x=test_2nd,y=start_num)) +
    facet_grid(sel_var_name~unit_price_lab,scale="free_y") +
    geom_tile(aes(fill=label_text),linewidth=0.1,alpha=1/2) +
    scale_fill_manual(values=fill_cols) +
    # QFT uptake rate
    # equiv point (both params same)
    geom_point(x=sqrt(qft_uptake_pct)*100,y=sqrt(qft_uptake_pct)*100, shape=19, # fill="blue",
              alpha=1/4,color="grey32",size=4,show.legend=F,inherit.aes=F) + # color="blue",
    # equivalent uptake curve
    stat_function(fun=function(x) 100*(qft_uptake_pct*100)/x,alpha=2/3) +
    # LABELS
    geom_text(aes(label=sel_var_lab,color=I(text_highlight) ),show.legend=F) + 
    # AXES settings
    scale_x_continuous(limits=axes_lim+1,breaks=axes_breaks,expand=expansion(0.01)) +
    scale_y_continuous(limits=axes_lim+1,breaks=axes_breaks,expand=expansion(0.01)) +
    scale_alpha_identity() +
    labs(x="% return for 2nd C-Tb test",y="% accept treatment (if test +ve)",
         fill="", alpha="",# subtitle=subtitle_str, # title=title_str, 
         caption=paste0(subtitle_str,"\n",caption_string)  ) +
    theme_bw() + l_plot$standard_theme +
    theme(plot.caption=element_text(size=12), # color="red",
          axis.text.x=element_text(angle=0), 
          legend.key=element_rect(colour="black",linewidth=0.2),
          # legend.box.background=element_rect(color="black",linewidth=0.3),
          legend.text=element_text(size=16), legend.position="top") +
    guides(fill=guide_legend(nrow=1)) # ,alpha="none"
  print(p)
  
  # output_subfolder <- gsub("_","",
  #     gsub("all_results_single_incremental_case|\\.csv","",
  #       last(unlist(strsplit(split = "/", 
  #         attr(all_results_single_incremental_case, "source_file") ) 
  #         ) ) ))
  #   print(output_subfolder)

  if (subfolder_name=="QFT_fixed_CTb_vary") {
      subfolder_name=file.path(subfolder_name,"default") }
    file_full <- file.path("output/full_cea_model",
      subfolder_name,"test2return_treatm_acc_plane_ALLVAR.png")
    print(subfolder_name)
    
  # SAVE
  if (save_flag) {

      # file.path("output/full_cea_model",
      # subfolder_name, output_subfolder,
      # paste0("test2return_treatm_acc_plane_ALLVAR_min",
      # min(sel_price_vals),"_max",max(sel_price_vals),
      # ".png") )
    print(file_full)
    
    # SAVE
    ggsave(filename = file_full,width=38,height=28,units="cm")
  }
} )



### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# check dependence of incremental cost on start (acceptance) rate

if (F) {
  
bind_rows(
  old_table|> mutate(type="old-model"),
  all_results_single_incremental_case |> 
    mutate(type="new-model")
  ) |>
    filter(
      abs(test_2nd / 0.05 - round(test_2nd / 0.05)) < 1e-8, 
      c_ctb %in% seq(10,22,4)) |>
  mutate(c_ctb=paste0(c_ctb," (£, unit price)"),
    # c_ctb=factor(c_ctb,levels = unique(c_ctb))
    ) |>
ggplot(aes(x=start,y=`Incremental cost`/1e3,
    group=interaction(test_2nd,type),color=type)) + 
  facet_wrap(~c_ctb) +
  geom_line() + 
  labs(x="acceptance (start)",y="increm. cost (thousand £)") + 
  theme_bw() + l_plot$standard_theme 

file.path( "output/full_cea_model", subfolder_name,
           paste0("increm_cost_model_comp", ".png") ) |>
      ggsave(width=38,height=28,units="cm")
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# THIS REPRODUCES FIGURE 4 OF THE PAPER, WHERE WE SHOW 
# 3 HYPOTHETICAL SCENARIOS OF IMPROVING CASCADE PARAMETERS, 
# STARTING FROM DIFFERENT INITIAL VALUES
#
# PLOT DISCRETE heatmap of ICERs/cost. eff regions
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness
# FOR SELECTED UNIT PRICE and METRICS (increm QALY, cost)

local({
  
  save_flag <- F
  all_sel_var_names <- paste0(c("NMB","increm_cost","QALY","ICER"),"_label")
  # results to show: at what unit price?
  sel_unit_price <- 12
  
  # we shld only look at cases where uptake is same or higher as for QFT, ie there are QALY gains
  all_results_single_incremental_case <- all_results_single_incremental_case %>%
    filter(`Incremental QALY`>=0)
    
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
  n_ppl_sim <- 1e4
  # qft_uptake_pct <- 45
  qft_uptake_pct <- with(all_results_single_incremental_case,min(start))*100
  # THRESHOLDS
  wtp_val <- 2e4; n_disp_row <- 5
  # axes breaks
  axes_breaks <- seq.default(floor(qft_uptake_pct/5)*5,100,10)
  axes_lim <- c(qft_uptake_pct-1,95)
  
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
    mutate(sparse_flag=(test_2nd == label_flag_min_ind) & 
                          abs(test_2nd-label_min_qaly_ind)<3,
           truth_crit=(label_flag & !sparse_flag) | label_min_qaly,
           ICER_k=ifelse(abs(ICER/1e3)>10,round(ICER/1e3),round(ICER/1e3,1)),
           ICER_label=ifelse(truth_crit, paste0(as.character(ICER_k),"k"),""),
           ICER_label=ifelse( (truth_crit) & ICER<0,"<0",ICER_label),
           QALY_label=ifelse( truth_crit, # 
                              as.character(round(`Incremental QALY`,1)),""), 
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
    mutate(sel_var_name=gsub("QALY","incremental QALY ",
              gsub("increm_","incremental ",sel_var_name)),
           sel_var_lab=gsub("QALY","incremental QALY ",
              gsub("increm_","incremental ",sel_var_lab) ) ) %>%
ggplot(aes(x=test_2nd,y=start_num)) +
    facet_wrap(~sel_var_name,nrow=1) +
    geom_tile(aes(fill=label_text), alpha=1/2, linewidth=0.1) +
    scale_fill_manual(values=fill_cols) +
    stat_function(fun=function(x) qft_uptake_pct*100/x,alpha=2/3) +
    ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
    # SCENARIO 1 (DIAGONAL)
    # 1/1
    annotate("text",x=sqrt(0.45)*100-6,y=sqrt(0.45)*100,label="Scenario 1",size=5) +
    annotate(geom="point",x=sqrt(0.45)*100,y=sqrt(0.45)*100,size=4,color="grey30") +
    annotate("segment",x=67.1,y=67.1,xend=69,yend=69,size=1,
         arrow=arrow(length=unit(0.25,"cm")),alpha=1/2) +
    # 1/2
    annotate(geom="point",x=70,y=70,shape=21,
		    	color="blue",alpha=0.6,size=11,stroke=2) +
    annotate("segment",x=71,y=71,xend=74,yend=74,size=1,
         arrow=arrow(length=unit(0.25,"cm")),alpha=1/2) +
    # 1/3
    annotate(geom="point",x=75,y=75,shape=21,color="darkgreen",
		      alpha=0.6,size=11,stroke=2) +
    ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
    # SCENARIO 2
    # 1/3
    annotate(geom="point",x=90,y=50,shape=21,alpha=1/2,size=11,stroke=2) +
    annotate("text",x=90-7,y=50,label="Scenario 2",size=5) +
    annotate("segment",x=90,xend=90,y=51.5,yend=58.5,size=1,
         arrow=arrow(length=unit(0.25,"cm")),alpha=1/2) +
    # 2/3
    annotate(geom="point",x=90,y=60,shape=21,alpha=1/2,size=11,color="blue",stroke=2) +
    annotate("segment",x=90,xend=90,y=61,yend=68.5,size=1,
        arrow=arrow(length=unit(0.25,"cm")),alpha=1/2) +
    # 3/3
    annotate(geom="point",x=90,y=70,shape=21,
		    alpha=1/2,size=11,color="darkgreen",stroke=2) +
    ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###  
    # 3rd start point
    annotate(geom="point",x=50,y=90,shape=21,alpha=1/2,size=11,stroke=2) +
    annotate("text",x=50,y=90+3,label="Scenario 3",size=5) +
    # arrow (3/2 point)
    annotate("segment",x=52,xend=58.5,y=90,yend=90,size=1,
         arrow=arrow(length=unit(0.25,"cm")),alpha=1/2) +
    annotate(geom="point",x=60,y=90,shape=21,
		    alpha=1/2,size=11,color="red",stroke=2) +
    # arrow (3/3 point)
    annotate("segment",x=61.5,xend=78.5,y=90,yend=90,size=1,
         arrow=arrow(length=unit(0.25,"cm")),alpha=1/2) +
    annotate(geom="point",x=80,y=90,shape=21,alpha=1/2,
		      size=11,color="darkgreen",stroke=2) +
    # LABELS
    geom_text(aes(label=sel_var_lab,color=I(text_highlight),size=4 ),show.legend=F) + 
    ### AXES SETTINGS
    scale_x_continuous(limits=axes_lim+1,breaks=axes_breaks,
            expand=expansion(0.01)) + # 
    scale_y_continuous(limits=axes_lim+1,breaks=axes_breaks,
      expand=expansion(0.01)) + # limits=axes_lim,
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
  if (save_flag) {
    # file.path("output/full_cea_model", subfolder_name,
    #        "test2return_treatm_acc_plane_ALLVAR_SEL_UNITPR.png") %>%
    #   ggsave(width=32,height=20,units="cm")
    
        output_subfolder <- gsub("_","",
      gsub("all_results_single_incremental_case|\\.csv","",
        last(unlist(strsplit(split = "/", 
          attr(all_results_single_incremental_case, "source_file") )))))
    print(output_subfolder)
    
    if (nchar(output_subfolder)==0) {output_subfolder="default"}
    
    file_full <- file.path("output/full_cea_model", 
      subfolder_name, output_subfolder,
      paste0("test2return_treatm_acc_plane_ALLVAR_SEL_UNITPR",
      min(sel_price_vals),"_max",max(sel_price_vals),
      ".png") ) 
    # print(file_full)
    # SAVE  
    ggsave(filename = file_full,width=38,height=28,units="cm")
    
  }
  
} )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# continuous heatmap ALL VARIABLES
# SI FIGURE 1

# PLOT continuous heatmap of ICERs/Increm QALY/NMB/Increm cost
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness

local( {
  
  save_flag <- T
  all_sel_vars <- c("NMB_label","cost_label","QALY_label","ICER_label") # 
  list_plot <- list()
  
    # we shld only look at cases where uptake is same or higher as for QFT, ie there are QALY gains
  all_results_single_incremental_case <- all_results_single_incremental_case %>%
    filter(`Incremental QALY`>=0)

  sel_price_vals <- seq.default(8,20,4)
  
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
    
    qft_uptake_pct <- with(all_results_single_incremental_case,min(start))*100
    sel_var_string <- gsub("cost","Incremental cost",sel_var_string)
    qaly_pps_thr <- 1e-4
    incr_cost_thr <- 0.1
    title_str <- paste0("C-Tb vs QFT: NMB (thousand £), incremental cost (thousand £)\n",
                        "incremental QALYs, ICER (thousand £)")
    subtitle_str <- paste0("━━ final uptake same as for QFT (",qft_uptake_pct,"%). ",
                         "● both return (",round(sqrt(qft_uptake_pct/100)*100,1),
                          "%) and treatment acceptance (",
                          round(sqrt(qft_uptake_pct/100)*100,1),"%) same as for QFT")
    # "QFT treatment uptake=45%=(67% return rate) x (67% treatment acceptance)"
    caption_string <- paste0("QALY gain/loss threshold=",qaly_pps_thr,
           ", increm. cost gain/loss threshold=£",incr_cost_thr," (per capita)")
    n_ppl_sim <- 1e4
    # qft_uptake_pct <- 45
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
               `Incremental QALY`/n_ppl_sim < -qaly_pps_thr ~ names(fill_cols)[1],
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
          ( (round(start_num)-1) %% n_disp_row==0) & 
          ( (round(test_2nd)-1) %% n_disp_row == 0) & 
          test_2nd<axes_lim[2] & start_num<axes_lim[2]) %>% 
      ungroup() %>%
      mutate(
        ICER_val_show=ifelse(`Incremental QALY`/n_ppl_sim>qaly_pps_thr,ICER/1e3,NA),
        ICER_k=ifelse(abs(ICER_val_show)>10,round(ICER_val_show),round(ICER_val_show,1)),
        ICER_lab_tr_val=label_flag & !is.na(ICER_val_show) & 
          `Incremental QALY`/n_ppl_sim>qaly_pps_thr,
        ICER_label=ifelse(ICER_lab_tr_val, paste0(as.character(ICER_k),"k"),""),
        ICER_label=ifelse(ICER<0 & ICER_lab_tr_val,"<0",ICER_label),
        QALY_val_show=`Incremental QALY`,
        QALY_label=case_when(label_flag & QALY_val_show>=0 ~ 
            as.character(signif(QALY_val_show,2)),T ~ ""),
        NMB_val_show=inb/1e3,
        NMB_label=ifelse(label_flag,paste0(round(NMB_val_show),"k"),""),
        cost_val_show=`Incremental cost`/1e3,
        cost_label=case_when( label_flag ~ paste0(round(cost_val_show),"k"), T ~ "")
      ) %>% 
      filter(c_ctb %in% sel_price_vals)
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
      # QFT uptake rate
      geom_point(x=sqrt(qft_uptake_pct/100)*100,y=sqrt(qft_uptake_pct/100)*100,shape=19, # fill="blue",
                 color="grey33",alpha=1/2,size=4,show.legend=F,inherit.aes=F) + # color="blue",
      # LABELS
      geom_text(aes(label=.data[[sel_var]], color=I(text_highlight) ),show.legend=F) + 
      # axes settings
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
    if (save_flag) {
    
    output_subfolder <- gsub("_","",
      gsub("all_results_single_incremental_case|\\.csv","",
        last(unlist(strsplit(split = "/", 
          attr(all_results_single_incremental_case, "source_file") )))))
    # print(output_subfolder)
    
    if (nchar(output_subfolder)==0) {output_subfolder="default"}
    
    file_full <- file.path("output/full_cea_model", 
      subfolder_name, output_subfolder,
      paste0("test2return_treatm_acc_plane_cont_col_ALL_VARS_min",
      min(sel_price_vals),"_max",max(sel_price_vals),
      ".png") ) 
    print(file_full)
    # SAVE  
    ggsave(filename = file_full,width=38,height=28,units="cm")
  }
  # if (save_flag) {
  #   file.path("output/full_cea_model", subfolder_name,
  #   "test2return_treatm_acc_plane_cont_col_ALL_VARS.png") %>%
  #     ggsave(width=38,height=28,units="cm")
  #   }
  
} )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# SAME AS DISCRETE HEATMAP PLOT, BUT ONE CEA VARIABLE PER PLOT
# DISCRETE heatmap of ICERs/cost. eff regions
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness
# COLOR CODE by cost eff region

local({
  
  save_flag <- T
  fill_cols <- c(
    "QALY loss"="snow", # 1
    "QALY same,\ncost higher"="red",  # 2
    "QALY same,\ncost same"="black", # 3
    "QALY same,\ncost lower"="lightblue", # 4
    "QALY gain,\nICER>£20k"="pink",      # 5
    "QALY gain,\nICER≤£20k"="lightgreen", # 6
    "QALY gain,\ncost saving"="steelblue") # 7
  
    safe_min <- function(x) { x <- x[!is.na(x)]; if (length(x) == 0) {NA_real_} else {min(x)} }
    
    
    
  # we shld only look at cases where uptake is same or higher as for QFT, ie there are QALY gains
  all_results_single_incremental_case <- all_results_single_incremental_case %>%
    filter(`Incremental QALY`>=0)
  qft_uptake_pct <- with(all_results_single_incremental_case,min(start))
  sel_price_vals <- c(seq(8,max(all_results_single_incremental_case$c_ctb),4),18)
  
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
                         "● both return (", round(sqrt(qft_uptake_pct)*100,1),
                          "%) and treatment acceptance (",
                          round(sqrt(qft_uptake_pct)*100,1),"%) same as for QFT")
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
        `Incremental QALY`/n_ppl_sim < -qaly_pps_thr ~ names(fill_cols)[1],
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
              (round(start_num) %% n_disp_row==0) & 
              (round(test_2nd) %% n_disp_row == 0) & 
              test_2nd<axes_lim[2] & start_num<axes_lim[2]  ) %>%
    group_by(start_num) %>%
    mutate(label_min_qaly=safe_min(`Incremental QALY`[`Incremental QALY`>0]),
            label_min_qaly=`Incremental QALY`==label_min_qaly & 
              (round(start_num) %% n_disp_row == 0) & start_num<axes_lim[2] & 
              label_text %in% names(fill_cols)[2:4],
            label_min_qaly_ind=safe_min(test_2nd[label_min_qaly]),
            label_flag_min_ind=safe_min(test_2nd[label_flag])    ) %>%
    ungroup() %>%
    mutate(sparse_flag=(test_2nd == label_flag_min_ind) & 
              abs(test_2nd-label_min_qaly_ind)<5,
      ICER_k=ifelse(abs(ICER/1e3)>10,round(ICER/1e3),round(ICER/1e3,1)),
           ICER_label=ifelse((label_flag & !sparse_flag) | label_min_qaly, 
                        paste0(as.character(ICER_k),"k"),""),
           ICER_label=ifelse( ((label_flag & !sparse_flag) | label_min_qaly) & 
                          ICER<0,"<0",ICER_label),
           QALY_label=ifelse( (label_flag & !sparse_flag) | label_min_qaly, # 
             as.character(round(`Incremental QALY`,1)),""),
           NMB_label=ifelse(label_flag, paste0(round(inb/1e3),"k"),""),
           increm_cost_label=ifelse((label_flag & !sparse_flag) | label_min_qaly,
             paste0(round(`Incremental cost`/1e3),"k"),""),
           unit_price_lab=factor(paste0("unit price=£",c_ctb),
                     levels=paste0("unit price=£",unique(.data$c_ctb))) )  %>% 
    filter(c_ctb %in% sel_price_vals  )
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
if (save_flag) {
  file_tag <- paste0("test2return_treatm_acc_plane_",sel_var_file)
  # paste0("output/full_cea_model/", subfolder_name,
  #   "/test2return_treatm_acc_plane_",sel_var_file,".png") %>%
  #   ggsave(width=38,height=22,units="cm") 
      output_subfolder <- gsub("_","",
      gsub("all_results_single_incremental_case|\\.csv","",
        last(unlist(strsplit(split = "/", 
          attr(all_results_single_incremental_case, "source_file") )))))
    print(output_subfolder)
    
    if (nchar(output_subfolder)==0) {output_subfolder="default"}
    
    file_full <- file.path("output/full_cea_model", 
      subfolder_name, output_subfolder,
      paste0(file_tag,"_min",
      min(sel_price_vals),"_max",max(sel_price_vals),
      ".png") ) 
    print(file_full)
    # SAVE  
    ggsave(filename = file_full,width=38,height=28,units="cm")
  
  }
print(p)

  } # end of for loop
} )
