### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
# Cascade parameters same (and co-varying) for CTb and QFT

source("functions/cea_functions.R")

# equation for max affordable unit price
with(list(
  punit_QFT=26.5,
  rpos=0.2,
  pcallback=6.9,
  ptest2_neg_CTb=21.6,
  uptake=c(0.174,0.45)[1],
  # rret=sqrt(0.45),
  ptest2_pos_QFT=42.5,
  ptest2_pos_CTb=57.4),
  # calculation
  {rret=sqrt(uptake)
  punit_QFT + (1-rpos)*pcallback + rret*rpos*ptest2_pos_QFT - 
  rret*(rpos*ptest2_pos_CTb + (1-rpos)*ptest2_neg_CTb) }
  )
### 

# substituting in values
with(list(
  punit_QFT=26.5,
  rpos=0.2,
  pcallback=6.9,
  ptest2_neg_CTb=21.6,
  uptake=c(0.174,0.45)[1],
  # rret=sqrt(0.45),
  ptest2_pos_QFT=42.5,
  ptest2_pos_CTb=57.4),
  {
    rret=sqrt(uptake);
    33.4 - pcallback*rpos - rret*(21.6-6.7*rpos)
    }
  )

# if both parameters (r_ret,r_acc) equal --> up to what unit price C-Tb is cost saving?
# LINE PLOT

local({
  save_flag <- T
  
  sel_pos <- c(5,10,20,40)
  punit_QFT <- 26.5
  pcallback <- 6.9
  ptest2_pos_QFT <- 42.5
  ptest2_pos_CTb = 57.4
  ptest2_neg_CTb <- 21.6
  # uptake
  min_uptake <- 17.4
  default_uptake <- 0.174
  
  #   punit_QFT=26.5,rpos=0.2,pcallback=6.9,ptest2_neg_CTb=21.6,
  # rret=sqrt(0.45),ptest2_pos_QFT=42.5,ptest2_pos_CTb=57.4)
    default_thr_unit_pr <- with(list(r_pos=0.2,rret=sqrt(default_uptake)),
            punit_QFT + (1-r_pos)*pcallback + rret*0.2*ptest2_pos_QFT -
            rret*(r_pos*ptest2_pos_CTb + (1-r_pos)*ptest2_neg_CTb))
    
    x_breaks <- 1:12*5 # 8:20*5
    ret_max <- 60
    max_y_text <- 25
    
  p <- within(expand.grid(
    r_ret_test2=(min_uptake:ret_max)/100, # x=67.1,y=12.92,
    r_pos=(5:40)/100), {
      
      max_CTb_unitprice <- punit_QFT + (1-r_pos)*pcallback + 
            r_ret_test2*r_pos*ptest2_pos_QFT -
            r_ret_test2*(r_pos*ptest2_pos_CTb + (1-r_pos)*ptest2_neg_CTb)
      }) %>%
    filter((r_pos*100) %in% sel_pos) %>%
    ggplot(aes(x=r_ret_test2*100,y=max_CTb_unitprice,
               group=r_pos*100,color=factor(r_pos*100))) +
    geom_line(linewidth=1) +
    annotate(geom="point",x=sqrt(min_uptake/100)*100,y=default_thr_unit_pr,
          size=4,alpha=2/3) +
    annotate(geom = "text",x=sqrt(min_uptake/100)*100,y=max_y_text,
              label=paste0("£",round(default_thr_unit_pr,2)),size=7) +
    scale_color_manual(values = colorRampPalette(c("pink", "red"))(length(sel_pos))) +
    scale_x_continuous(breaks=x_breaks) +
    scale_y_continuous(limits=c(0,NA),breaks=0:(max_y_text+2)*2,expand=expansion(0.02)) +
    labs(x="return rate (%)",y="maximum affordable unit price for C-Tb (£)",
         color="% LTBI positivity"  ) + # guides(color=guide_colorsteps(position="inside")) +
    theme_bw() + l_plot$standard_theme +
    theme(legend.position="top") # legend.position="inside",
  print(p)
  # save
  if (save_flag) {
    paste0("output/full_cea_model/CTb_unitprice_ident_casc_pars",
      "_uptake",default_uptake,".png") %>% 
      ggsave(width=28,height=22,units="cm")
  }
})


### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# highest unit price that's cost saving
# in this scenario, the cascade parameters of C-Tb and QFT
# are identical, so the only comparison we make is in the incremental cost,
# asking up to what unit price C-Tb is cost saving

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# highest unit price that's cost saving
# in this scenario, the cascade parameters of C-Tb and QFT
# are identical, so the only comparison we make is in the incremental cost,
# asking up to what unit price C-Tb is cost saving

local({

  save_flag <- T
  min_uptake <- 17.4   # <-- changed from 45
  ctb_cost_2nd_app_posit <- 57.4 # 50.9
  ctb_cost_2nd_app_negat <- 21.6 # 19.2
  qft_cost_2nd_app_posit <- 42.5 # 37.7
  qft_test_unit_cost <- 26.5
  pcallback <- 6.9
  
  # x axis (return rate for 2nd appointment) display maximum
  x_max_disp <- 60
  # y axis (positivity) display maximum
  y_max_disp <- 30

  # 1st plot
  df_plot <- within(expand.grid(
    p_unit_CTb=5:qft_test_unit_cost,
    r_ret_test2=(min_uptake:x_max_disp)/100,
    r_pos=(10:y_max_disp)/100), {
      increm_cost <- (p_unit_CTb+r_ret_test2*(
        r_pos*ctb_cost_2nd_app_posit+(1-r_pos)*ctb_cost_2nd_app_negat)) -
        (qft_test_unit_cost + (1-r_pos)*pcallback + r_ret_test2*r_pos*qft_cost_2nd_app_posit) }) %>%
    group_by(p_unit_CTb) %>%
    filter(any(increm_cost<=0)) %>%
    group_by(r_pos,r_ret_test2) %>%
    summarise(p_unit_max={val<-max(p_unit_CTb[increm_cost<=0],na.rm=T); 
    ifelse(is.finite(val),val,NA)} )
  n_disp <- 5
  
  equiv_posit_range <- c(18, 22)
  
  # "equivalent" return rate where return% x positivity% reproduces min_uptake
  # (e.g. sqrt(0.45)*100 = 67.1 when min_uptake was 45) -- now derived so it
  # tracks min_uptake automatically instead of being hardcoded
  ref_point_x <- sqrt(min_uptake/100)*100
  ref_point_y <- mean(equiv_posit_range)
  
  # 2nd plot's x-axis (return rate) should zoom into the region around the
  # "equivalent" return rate ref_point_x, rather than spanning the full
  # min_uptake-x_max_disp range -- e.g. ref_point_x=41.7 -> window 30-50
  p2_x_margin <- 10
  p2_x_min <- round(ref_point_x/10)*10 - p2_x_margin
  p2_x_max <- round(ref_point_x/10)*10 + p2_x_margin
  
  # render plot
  p1 <- df_plot %>% 
    # select every n_disp-th grid point, counted from the grid's OWN
    # starting value rather than from round multiples of n_disp -- this
    # keeps "every 5th row/col" meaningful even though min_uptake (17.4)
    # is not itself a round number
    filter( (round(r_ret_test2*100 - min(r_ret_test2*100)) %% n_disp==0) & 
              (round(r_pos*100 - min(r_pos*100)) %% n_disp==0) ) %>%
    ggplot(aes(x=r_ret_test2*100, y=r_pos*100)) +
    geom_tile(aes(fill=p_unit_max), color="white",linewidth=0.2) +
    # geom_tile(data=. %>% filter(r_pos==0.2),fill=NA,color="blue",linewidth=1/2) +
    # FIX: previously mean(equiv_posit_range)[1]/[2] -- mean() collapses the
    # 2-element vector to a single number, so [2] returned NA and the rect
    # couldn't be drawn. Index the vector itself instead.
    geom_rect(xmin=min_uptake-2.5,xmax=x_max_disp,
              ymin=mean(equiv_posit_range)-1/2,ymax=mean(equiv_posit_range)+1/2,
              color="blue",fill=NA,linewidth=2) +
    geom_text(aes(label=round(p_unit_max, 1)), size=7) +
    scale_fill_gradient2(name="C-Tb maximum unit price (£)",
                         low="blue",mid="white",high="red",breaks=seq(6,18,by=2),
                         guide=guide_colorbar(ticks=T,frame.colour="black",
                         title.position="top",ticks.colour="black",barwidth=20)) +
    annotate(geom="point",x=ref_point_x,y=ref_point_y,color="blue",size=6,alpha=1/2) +
    labs(x="return rate (%) for 2nd appointment",y="positivity (%)") +
    scale_x_continuous(breaks=seq.default(ceiling(min_uptake/5)*5,x_max_disp,5),
      expand=expansion(0.01)) +
    # y breaks derived from y_max_disp to match the actual positivity data range
    scale_y_continuous(breaks=seq.default(10,y_max_disp,5),expand=expansion(0.01)) +
    theme_bw() + l_plot$standard_theme + 
    theme(panel.grid=element_blank(),axis.text=element_text(size=10),
          legend.position="top",axis.title.x=element_blank())
  
  # second plot
  all_results_single_incremental_case_vary <- read_csv(
    file.path(paste0(
      "files_for_figs/",
      "QFT_CTb_covary/", 
      "all_results_single_incremental_case_vary",
      "_uptake",min_uptake/100,".csv")) )
  
  df_plot_line <- all_results_single_incremental_case_vary %>%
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
    filter(test_2nd>=p2_x_min & test_2nd<=p2_x_max) %>%
    group_by(test_2nd) %>%
    summarise(max_c_ctb=first(max_c_ctb), # unique(max_c_ctb),
              QALY_gain=mean(QALY_gain)) %>%
    pivot_longer(!test_2nd) %>%
    mutate(name=ifelse(grepl("max",name),
                       "maximum unit price (£)\nwhere C-Tb cost-saving",
                       "QALY gain relative to baseline") ) %>%
    filter(grepl("QALY",name)) 
  
  # View(df_plot_line)
  
  # interpolated QALY gain at ref_point_x (sqrt(min_uptake/100)*100), since
  # there's no data row exactly at that x value -- used to overlay a faint
  # blue reference circle on p2, analogous to the one on p1
  ref_point_y_p2 <- approx(x=df_plot_line$test_2nd, y=df_plot_line$value,
                           xout=ref_point_x)$y
  df_ref_point_p2 <- data.frame(test_2nd=ref_point_x, value=ref_point_y_p2,
                                name=unique(df_plot_line$name))
  
  # PLOT
  p2 <- df_plot_line %>%
    ggplot(aes(x=test_2nd,y=value)) + 
    facet_wrap(~name,scale="free_y") +
    geom_point() + geom_smooth(method="lm") +
    # interpolated reference point at ref_point_x (sqrt(min_uptake/100)*100)
    geom_point(data=df_ref_point_p2, aes(x=test_2nd,y=value),
               color="blue", alpha=1/2, size=6, inherit.aes=FALSE) +
    # FLAG: x-axis now zoomed to window around ref_point_x (p2_x_min-p2_x_max)
    # instead of spanning the full min_uptake-x_max_disp range.
    # explicit limits= forces the FULL intended window to be drawn even if
    # the underlying CSV doesn't actually contain test_2nd values across the
    # whole range -- otherwise ggplot silently auto-scales to whatever data
    # happens to exist.
    scale_x_continuous(breaks=seq.default(p2_x_min,p2_x_max,5),
                        limits=c(p2_x_min,p2_x_max)) +
    # scale_y_continuous(breaks=1:20) +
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
              paste0("max_unitpriceheatmap_QALYgain_covar_params_minuptake",
                     min_uptake, ".png")) %>% 
      ggsave(width=36,height=18,units="cm")
  }
  
}
)



### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
# HEATMAP of same (r_ret - positivity, color code is max CTb unit price)

local({
  save_flag <- F

    punit_QFT <- 26.5
    pcallback <- 6.9
    ptest2_pos_QFT <- 42.5
    ptest2_pos_CTb = 57.4
    ptest2_neg_CTb <- 21.6
    rret_min <- 17.4
    rret_max <- 75
    
  df_plot <- within(expand.grid(
    p_unit_CTb = 5:25,
    r_ret_test2 = (rret_min:rret_max)/100,
    r_pos = (10:40)/100), {
      increm_cost <- (p_unit_CTb + 
        r_ret_test2*(r_pos*ptest2_pos_CTb+(1-r_pos)*ptest2_neg_CTb)) -
        (punit_QFT + (1-r_pos)*pcallback + r_ret_test2*r_pos*ptest2_pos_QFT) 
      }) %>%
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
                         guide=guide_colorbar(ticks=T,frame.colour="black",
                           ticks.colour="black",barheight=15)) +
    annotate(geom="point",x=sqrt(rret_min*100),y=20,color="blue",size=9,alpha=1/2) + # stroke=3,
    labs(x="return rate (%) for 2nd appointment",y="positivity (%)") +
    scale_x_continuous(breaks=seq.default(round(rret_min/5)*5,rret_max,5),
      expand=expansion(0.01)) +
    scale_y_continuous(breaks=seq.default(10,40,5),expand=expansion(0.01)) +
    theme_bw() + 
    theme(panel.grid=element_blank(),axis.text=element_text(size=10) ) +
    l_plot$standard_theme
  
  if (save_flag) {
    paste0("output/full_cea_model/CTb_unitprice_ident_casc_pars_heatmap",
      "_default_uptake",rret_min/100, ".png") %>% 
      ggsave(width=28,height=22,units="cm")  }
  print(p)
  
})

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
#
# picks
l_files$base_folder    <- l_files$base_folders[["old"]]
l_files$subfolder_name <- l_files$subfolders[["old_ctb_high_sensit"]]
l_files$file_name      <- l_files$files[["main"]]
l_files$file_path      <- file.path("files_for_figs",
                                    l_files$base_folder,
                                    l_files$subfolder_name,
                                    l_files$file_name)

# read
all_results_single_incremental_case <- read_csv(l_files$file_path)
attr(all_results_single_incremental_case, "source_file") <- l_files$file_path

# --- 1) heatmap with save ---

local({
  
  save_flag=T
  n_step_c_ctb=6
  n_step_tile=5
  disp_val_start=5
  
  d <- all_results_single_incremental_case %>%
    filter(c_ctb %in% seq(10, max(c_ctb), by=n_step_c_ctb)) %>%
    transmute(
      test_2nd, start, c_ctb,
      `Incremental QALY`=`Incremental QALY`,
      `Incremental cost`=`Incremental cost` / 1e3
    ) %>%
    pivot_longer(c(`Incremental QALY`, `Incremental cost`),
                 names_to="metric", values_to="value") %>%
    group_by(metric) %>%
    mutate(fill_scaled=scales::rescale(value,
             from=c(-max(abs(value)), max(abs(value))))) %>%
    ungroup()

  xk <- sort(unique(d$test_2nd)); yk <- sort(unique(d$start))
  d <- d %>%
    mutate(lab=ifelse(test_2nd %in% xk[seq(disp_val_start, length(xk)-3, n_step_tile)] &
                        start   %in% yk[seq(disp_val_start, length(yk)-3, n_step_tile)],
                        ifelse(grepl("QALY",metric), round(value,1),round(value)), ""))

  p <- ggplot(d, aes(factor(test_2nd), factor(start), fill=fill_scaled)) +
    geom_tile(colour="grey90", alpha=1/2) +
    geom_text(aes(label=lab), size =4.5) +
    facet_grid(metric ~ c_ctb, labeller=label_both) +
    scale_fill_gradient2(low="blue", mid="white", high="red",
                         midpoint=0.5, guide="none") +
    labs(x="test_2nd", y="start",
         caption="cost in £000s; fill rescaled within each row") +
    scale_y_discrete(breaks=function(x) x[seq(1, length(x), 5) + 5]) +
    scale_x_discrete(breaks=function(x) x[seq(1, length(x), 5) + 5]) +
    theme_bw() +
    theme(panel.grid=element_blank()) + l_plot$standard_theme
  print(p)

  if (save_flag) {
  f <- make_save_path("increm_QALY_cost_check.png", l_files, include_file_sub = FALSE)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  ggsave(f, p, width = 38, height = 24, units = "cm")
  print(f)
}
  
})

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# --- 2) product plot: where do incremental values cross zero? ---

local({
  
  save_flag=T
  d <- all_results_single_incremental_case %>%
    mutate(uptake_product=start * test_2nd) %>%
    transmute(
      uptake_product, c_ctb,
      `Incremental QALY`=`Incremental QALY`,
      `Incremental cost`=`Incremental cost` / 1e3
    ) %>%
    pivot_longer(c(`Incremental QALY`, `Incremental cost`),
                 names_to="metric", values_to="value")

  # after pivot_longer, before plotting:
d <- d %>%
  group_by(metric) %>%
  mutate(ylim=ifelse(metric == "Incremental QALY",
                       0.05* max(abs(value)), Inf)) %>%
  filter(abs(value) <= ylim) %>%
  select(-ylim) %>%
  ungroup()
  
  
  p2 <- ggplot(d, aes(uptake_product, value, colour=factor(c_ctb))) +
    geom_hline(yintercept=0, lty=2, colour="grey40") +
    geom_jitter(alpha=0.4, width=0.005, height=0) +
    facet_wrap(~metric, scales="free") + # ,nrow=2
    labs(x="uptake (start × test_2nd)", y="value (cost in £000s or QALYs)",
         colour="c_ctb") +
    theme_bw() + l_plot$standard_theme
  print(p2)

  if (save_flag) {
  f <- make_save_path("increm_cross_zero_check.png", l_files, include_file_sub = FALSE)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  ggsave(f, p2, width = 38, height = 28, units = "cm")
  print(f)
}
  
})

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# check dependence of incremental cost on start (acceptance) rate

local({
  save_flag=F
  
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

if (save_flag) {
  f <- make_save_path("increm_cost_model_comp.png",l_files)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  ggsave(f, width = 38, height = 28, units = "cm")
}

})

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# SAME AS DISCRETE HEATMAP PLOT, BUT ONE CEA VARIABLE PER PLOT
# DISCRETE heatmap of ICERs/cost. eff regions
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness
# COLOR CODE by cost eff region
#
# this version below SHOWS NEGATIVE VALUES for increm QALY!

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
    safe_max <- function(x) { x <- x[!is.na(x)]; if (length(x) == 0) {NA_real_} else {max(x)} }
  
    qft_uptake_pct <- with(all_results_single_incremental_case,min(start))  
    
  # we shld only look at cases where uptake is same or higher as for QFT, ie there are QALY gains
  # all_results_single_incremental_case <- all_results_single_incremental_case |>
  #   filter(`Incremental QALY`>=0)
  
  sel_price_vals <- all_results_single_incremental_case$c_ctb[1:4]
    # c(seq(8,max(all_results_single_incremental_case$c_ctb),4),18)
  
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
  
  n_ppl_sim <- 1e4; wtp_val <- 2e4; n_disp_row <- 3
  # qft_uptake_pct <- with(all_results_single_incremental_case,min(start))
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
  all_data <- all_results_single_incremental_case |>
      mutate(start=start*100, test_2nd=test_2nd*100) |>
    group_by(start) |>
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
                      levels=paste0("£",unique(.data$c_ctb))) ) |>
  group_by(label_text) |>
    mutate(row_id=row_number(),
           label_flag = (label_text %in% names(fill_cols)[c(4:7)]) & 
              # (round(start_num) %% n_disp_row==0) & 
              # (round(test_2nd) %% n_disp_row == 0) &
              dense_rank(test_2nd) %% n_disp_row == 0 &
              dense_rank(start_num) %% n_disp_row == 0 &
              test_2nd<axes_lim[2] & start_num<axes_lim[2]  ) |>
    group_by(start_num) |>
    mutate(
  label_min_qaly = safe_min(`Incremental QALY`[`Incremental QALY` > 0]),
  label_min_qaly = `Incremental QALY` == label_min_qaly & 
    start_num < axes_lim[2] & 
    label_text %in% names(fill_cols)[2:4],
  # NEW: max negative QALY (closest to zero from below)
  # label_neg_qaly = safe_max(`Incremental QALY`[`Incremental QALY` < 0]),
  # label_neg_qaly = `Incremental QALY` == label_neg_qaly & 
  #           (start_num/100) * (test_2nd/100) >= 0.45 &
  #           start_num < axes_lim[2] & 
  #           label_text %in% names(fill_cols)[2:4],
  label_neg_qaly = `Incremental QALY` < 0 & 
    (start_num/100) * (test_2nd/100) >= 0.45 &
    dense_rank(test_2nd) %% n_disp_row == 0 &
    start_num < axes_lim[2] & 
    label_text %in% names(fill_cols)[1:4],
  label_min_qaly_ind = safe_min(test_2nd[label_min_qaly]),
  label_max_neg_ind  = safe_min(test_2nd[label_neg_qaly]),
  label_flag_min_ind = safe_min(test_2nd[label_flag])
  ) |>
    ungroup() |>
    mutate(
       label_neg_qaly = label_neg_qaly & 
            dense_rank(start_num) %% n_disp_row == 0,
      sparse_flag=(test_2nd == label_flag_min_ind) & 
              abs(test_2nd-label_min_qaly_ind)<5,
      ICER_k=ifelse(abs(ICER/1e3)>10,round(ICER/1e3),round(ICER/1e3,1)),
      ICER_label = ifelse((label_flag & !sparse_flag) | label_min_qaly | label_neg_qaly,
                    paste0(as.character(ICER_k), "k"), ""),
      ICER_label = ifelse(((label_flag & !sparse_flag) | label_min_qaly | label_neg_qaly) &
                    ICER < 0, "<0", ICER_label),
      QALY_label = ifelse((label_flag & !sparse_flag) | label_min_qaly | label_neg_qaly,
                    as.character(round(`Incremental QALY`, 1)), ""),
      increm_cost_label = ifelse((label_flag & !sparse_flag) | label_min_qaly | label_neg_qaly,
                           paste0(round(`Incremental cost` / 1e3), "k"), ""),
      
      NMB_label=ifelse(label_flag, paste0(round(inb/1e3),"k"),""),
      
      # increm_cost_label=ifelse((label_flag & !sparse_flag) | label_min_qaly,
      #        paste0(round(`Incremental cost`/1e3),"k"),""),
           unit_price_lab=factor(paste0("unit price=£",c_ctb),
                     levels=paste0("unit price=£",unique(.data$c_ctb))) )  |> 
    filter(c_ctb %in% sel_price_vals  )
  levels(all_data$label_text) <- names(fill_cols)

  # print(all_data %>% 
  #   select(matches("mental QALY|QALY_label|start|test_2nd|c_ctb")) |> # |flag|label_min_qaly|label_neg_qaly
  #   filter(start_num*test_2nd/1e4 > 0.5)
  #   )
  # all_data %>% 
  # filter(`Incremental QALY` < 0, (start_num/100)*(test_2nd/100) >= 0.45) |>
  # distinct(label_text) |> print()
  
# PLOT
p <- all_data |>
  filter((start_num >= axes_lim[1] & start_num <= axes_lim[2]) & 
           (test_2nd >= axes_lim[1] & test_2nd <= axes_lim[2]) ) |>
  mutate(text_highlight=case_when(
    (grepl("ICER",sel_var) & ICER>2e4) | 
    (grepl("QALY",sel_var) & `Incremental QALY`<0) |  
    (grepl("NMB",sel_var) & inb<0) |
    (grepl("cost",sel_var) & ICER>2e4)  ~ "red",
    (grepl("cost",sel_var) & `Incremental cost`<0) |
    (grepl("ICER",sel_var) & ICER<0) ~ "blue", .default="black")   ) |>
ggplot(aes(x=test_2nd,y=start_num)) +
  facet_wrap(~unit_price_lab,scale="free_y") +
  geom_tile(aes(fill=label_text), alpha=1/2, linewidth=0.1,color="white") +
  scale_fill_manual(values=fill_cols) +
  # LABELS
  geom_text(aes(label=.data[[sel_var]],color=I(text_highlight) ),show.legend=F,size=3.5) + 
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
  f <- make_save_path(
    paste0("test2return_treatm_acc_plane_", sel_var_file,
           "_min", min(sel_price_vals), "_max", max(sel_price_vals), "_neg_vals.png"),
    l_files,
    include_file_sub=F )
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  ggsave(f, width = 38, height = 28, units = "cm")
  print(f)
}
print(p)

  } # end of for loop
} )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# x-axis % return for 2nd test
# panels (rows): increm QALY, increm cost, ICER
# lines connect simulations with the acceptance rate (which is also colour code)

local({
  save_flag <- T
  sel_price_vals <- seq.default(8, 20, 4)
  qft_uptake_pct <- with(all_results_single_incremental_case, min(start)) * 100
  axes_lim <- c(qft_uptake_pct - 1, 99)
  n_sel_start <- 5

  # captions from original plot
  subtitle_str <- paste0(
    "○ final uptake same as for QFT (", qft_uptake_pct, "%). "
    )
  caption_str <- paste0(
    "ICER shown only for -£20k < ICER < £50k and where incremental QALY > 0.1. ",
    "Dashed line=£20k WTP threshold")

  base <- all_results_single_incremental_case |>
    mutate(start=start * 100, test_2nd=test_2nd * 100) |>
    filter(c_ctb %in% sel_price_vals)

  # sparse set of acceptance values for lines
  sk <- sort(unique(base$start))
  sel_start <- sk[seq(1, length(sk), n_sel_start)]
  base <- base |> filter(start %in% sel_start)

  prep <- function(metric_col, scale_div=1) {
    base |>
      transmute(start_num=start, test_2nd, c_ctb,
                value=.data[[metric_col]] / scale_div) |>
      group_by(c_ctb, start_num) |>
      mutate(prod=start_num * test_2nd / 100,
             qft_match=abs(prod - qft_uptake_pct) ==
                         min(abs(prod - qft_uptake_pct))) |>
      ungroup() |>
      mutate(unit_price_lab=factor(paste0("unit price=£", c_ctb),
               levels=paste0("unit price=£", sort(unique(c_ctb)))))
  }

  mk <- function(dat, ylab, show_x=FALSE, show_strip=TRUE, faceted=TRUE, hline=0) {
    p <- ggplot(dat, aes(test_2nd, value, colour=start_num,
                         group=start_num)) +
      geom_hline(yintercept=hline, lty=2, colour="grey50") +
      geom_line() + # alpha=0.7 # geom_point(size=1.2, alpha=0.7) +
      geom_point(data=~subset(.x, qft_match),
                 shape=21, fill=NA, colour="black",
                 size=2, stroke=0.6) +
      scale_colour_viridis_c(name="% accept\ntreatment",
        guide=guide_colourbar(barwidth=1.2, barheight=20,
                                title.position="top",
                                title.theme=element_text(size=14,
                                  margin=margin(b=8)))) +
      scale_x_continuous(breaks=seq(qft_uptake_pct, 100, 10),
                         limits=axes_lim, expand=expansion(0.02)) +
      labs(x=if (show_x) "% return for 2nd C-Tb test" else NULL, y=ylab) +
      theme_bw() + l_plot$standard_theme +
      theme(axis.text.x=if (show_x) element_text() else element_blank(),
            strip.background=if (show_strip) element_rect() else element_blank(),
            strip.text=if (show_strip) element_text() else element_blank())
    if (faceted) p <- p + facet_grid(~ unit_price_lab)
    p
  }

  # QALY: single panel
  d_qaly <- prep("Incremental QALY") |>
    filter(c_ctb == sel_price_vals[1])
  p_qaly <- mk(d_qaly, "Incremental\nQALY",
               show_x=FALSE, show_strip=FALSE, faceted=FALSE) +
    theme(axis.text.x=element_text()) +
    labs(subtitle=subtitle_str) + l_plot$standard_theme

  # Cost: faceted by price
  p_cost <- mk(prep("Incremental cost", 1e3), "Incremental cost\n(£000s)",
               show_x=FALSE, show_strip=TRUE)

  # ICER: faceted by price
  d_icer <- base |>
    transmute(start_num=start, test_2nd, c_ctb,
              inc_qaly=`Incremental QALY`,
              value=ICER / 1e3) |>
    group_by(c_ctb, start_num) |>
    mutate(prod=start_num * test_2nd / 100,
           qft_match=abs(prod - qft_uptake_pct) ==
                       min(abs(prod - qft_uptake_pct))) |>
    ungroup() |>
    mutate(unit_price_lab=factor(paste0("unit price=£", c_ctb),
             levels=paste0("unit price=£", sort(unique(c_ctb))))) |>
    filter(# prod >= qft_uptake_pct,
           inc_qaly > 0.05,
           value > -20,
           value < 50)

  p_icer <- mk(d_icer, "ICER\n(£000s)",
               show_x=TRUE, show_strip=FALSE, hline=c(0,20)) +
    labs(caption=caption_str) + theme(plot.caption=element_text(size=12))

  library(patchwork)
  final <- (p_qaly / p_cost / p_icer) +
    plot_layout(guides="collect", heights=c(1, 1, 1)) &
    theme(legend.position="right",
      plot.subtitle=element_text(size=12),
      legend.text=element_text(size=12))

  print(final)

  if (save_flag) {
    f <- make_save_path(paste0("test2return_lines_3row_min",
                               min(sel_price_vals), "_max",
                               max(sel_price_vals), ".png"), l_files)
    dir.create(dirname(f), recursive=TRUE, showWarnings=FALSE)
    ggsave(f, final, width=38, height=26, units="cm")
    print(f)
  }
})

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# x-axis % return for 2nd test
# panels (rows): increm QALY, increm cost, ICER
# vertical lines connect simulations at the same return rate,
# acceptance rate is color code

local({
  save_flag <- T
  sel_price_vals <- seq.default(8, 20, 4)
  qft_uptake_pct <- with(all_results_single_incremental_case, min(start)) * 100
  axes_lim <- c(qft_uptake_pct - 1, 99)
  n_sel_test <- 5

  # captions from original plot
  subtitle_str <- paste0(
    "○ final uptake same as for QFT (", qft_uptake_pct, "%). "
    # ,
    # "\u25CF both return (", round(sqrt(qft_uptake_pct/100)*100, 1),
    # "%) and treatment acceptance (",
    # round(sqrt(qft_uptake_pct/100)*100, 1), "%) same as for QFT"
    )
  caption_str <- paste0(
    "ICER shown only for -£20k < ICER < £50k and where incremental QALY > 0.1. ", #  and cost > 0
    "Dashed line=£20k WTP threshold")

  base <- all_results_single_incremental_case |>
    mutate(start=start * 100, test_2nd=test_2nd * 100) |>
    filter(c_ctb %in% sel_price_vals)
  tk <- sort(unique(base$test_2nd))
  sel_test <- tk[seq(1, length(tk), n_sel_test)]

  prep <- function(metric_col, scale_div=1) {
    base |>
      filter(test_2nd %in% sel_test) |>
      transmute(start_num=start, test_2nd, c_ctb,
                value=.data[[metric_col]] / scale_div) |>
      group_by(c_ctb, test_2nd) |>
      mutate(prod=start_num * test_2nd / 100,
             qft_match=abs(prod - qft_uptake_pct) ==
                         min(abs(prod - qft_uptake_pct))) |>
      ungroup() |>
      mutate(unit_price_lab=factor(paste0("unit price=£", c_ctb),
               levels=paste0("unit price=£", sort(unique(c_ctb)))))
  }

  mk <- function(dat, ylab, show_x=FALSE, show_strip=TRUE, faceted=TRUE, hline=0) {
    p <- ggplot(dat, aes(test_2nd, value)) +
      geom_hline(yintercept=hline, lty=2, colour="grey50") +
      geom_line(aes(group=test_2nd), colour="grey85") +
      geom_point(aes(colour=start_num), size=2) +
      geom_point(data=~subset(.x, qft_match),
                 shape=21, fill=NA, colour="black",
                 size=4, stroke=0.8) +
      scale_colour_viridis_c(name="% accept\ntreatment",
        guide=guide_colourbar(barwidth=1.2, barheight=20,
                                title.position="top",
                                title.theme=element_text(size=14,
                                  margin=margin(b=8)))) +
      scale_x_continuous(breaks=sel_test, limits=axes_lim,
                         expand=expansion(0.02)) +
      labs(x=if (show_x) "% return for 2nd C-Tb test" else NULL, y=ylab) +
      theme_bw() + l_plot$standard_theme +
      theme(axis.text.x=if (show_x) element_text() else element_blank(),
            strip.background=if (show_strip) element_rect() else element_blank(),
            strip.text=if (show_strip) element_text() else element_blank() )
    if (faceted) p <- p + facet_grid(~ unit_price_lab)
    p
  }

  # QALY: single panel
  d_qaly <- prep("Incremental QALY") |>
    filter(c_ctb == sel_price_vals[1])
  p_qaly <- mk(d_qaly, "Incremental\nQALY",
               show_x=FALSE, show_strip=FALSE, faceted=FALSE) +
    theme(axis.text.x=element_text()) +
    labs(subtitle=subtitle_str) + l_plot$standard_theme

  # Cost: faceted by price
  p_cost <- mk(prep("Incremental cost", 1e3), "Incremental cost\n(£000s)",
               show_x=FALSE, show_strip=TRUE)

  # ICER: faceted by price
  d_icer <- base |>
    filter(test_2nd %in% sel_test) |>
    transmute(start_num=start, test_2nd, c_ctb,
              inc_qaly=`Incremental QALY`,
              value=ICER / 1e3) |>
    group_by(c_ctb, test_2nd) |>
    mutate(prod=start_num * test_2nd / 100,
           qft_match=abs(prod - qft_uptake_pct) ==
                       min(abs(prod - qft_uptake_pct))) |>
    ungroup() |>
    mutate(unit_price_lab=factor(paste0("unit price=£", c_ctb),
             levels=paste0("unit price=£", sort(unique(c_ctb))))) |>
    filter(prod >= qft_uptake_pct,
           inc_qaly > 0.05,
           value > -20, 
           value < 50)
  
  p_icer <- mk(d_icer, "ICER\n(£000s)",
               show_x=TRUE, show_strip=FALSE, hline=c(0,20)) +
    labs(caption=caption_str) + theme(plot.caption=element_text(size=12))

  library(patchwork)
  final <- (p_qaly / p_cost / p_icer) +
    plot_layout(guides="collect", heights=c(1, 1, 1)) &
    theme(legend.position="right",
      plot.subtitle=element_text(size=12),
      legend.text=element_text(size=12))

  print(final)

  if (save_flag) {
    f <- make_save_path(paste0("test2return_vslice_3row_min",
                               min(sel_price_vals), "_max",
                               max(sel_price_vals), ".png"), l_files)
    dir.create(dirname(f), recursive=TRUE, showWarnings=FALSE)
    ggsave(f, final, width=38, height=26, units="cm")
    print(f)
  }
})

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# x-axis % accept treatment
# panels (rows): increm QALY, increm cost, ICER
# lines connect simulations with the same return rate (which is also colour coded)
# mirror of the test_2nd-on-x-axis version

local({
  save_flag <- T
  sel_price_vals <- seq.default(8, 20, 4)
  qft_uptake_pct <- with(all_results_single_incremental_case, min(start)) * 100
  axes_lim <- c(qft_uptake_pct - 1, 99)
  n_sel_test <- 5   # every 5th return-rate value for lines

  subtitle_str <- paste0(
    "○ final uptake same as for QFT (", qft_uptake_pct, "%). "
    )
  caption_str <- paste0(
    "ICER shown only for -£20k < ICER < £50k and where incremental QALY > 0.1. ",
    "Dashed line=£20k WTP threshold")

  base <- all_results_single_incremental_case |>
    mutate(start=start * 100, test_2nd=test_2nd * 100) |>
    filter(c_ctb %in% sel_price_vals)
  test_range <- range(base$test_2nd)

  # sparse set of return-rate values for lines
  tk <- sort(unique(base$test_2nd))
  sel_test <- tk[seq(1, length(tk), n_sel_test)]
  base <- base |> filter(test_2nd %in% sel_test)

  prep <- function(metric_col, scale_div=1) {
    base |>
      transmute(start_num=start, test_2nd, c_ctb,
                value=.data[[metric_col]] / scale_div) |>
      group_by(c_ctb, test_2nd) |>
      mutate(prod=start_num * test_2nd / 100,
             qft_match=abs(prod - qft_uptake_pct) ==
                         min(abs(prod - qft_uptake_pct))) |>
      ungroup() |>
      mutate(unit_price_lab=factor(paste0("unit price=£", c_ctb),
               levels=paste0("unit price=£", sort(unique(c_ctb)))))
  }

  mk <- function(dat, ylab, show_x=FALSE, show_strip=TRUE, faceted=TRUE, hline=0) {
    p <- ggplot(dat, aes(start_num, value, colour=test_2nd,
                         group=test_2nd)) +
      geom_hline(yintercept=hline, lty=2, colour="grey50") +
      geom_line() +
      geom_point(data=~subset(.x, qft_match),
                 shape=21, fill=NA, colour="black",
                 size=2, stroke=0.6) +
      scale_colour_viridis_c(name="% return\nfor 2nd test",
          limits=test_range,
          guide=guide_colourbar(barwidth=1.2, barheight=20,
                        title.position="top",
                        title.theme=element_text(size=14,
                          margin=margin(b=8)))) +
      scale_x_continuous(breaks=seq(qft_uptake_pct, 100, 10),
                         limits=axes_lim, expand=expansion(0.02)) +
      labs(x=if (show_x) "% accept treatment" else NULL, y=ylab) +
      theme_bw() + l_plot$standard_theme +
      theme(axis.text.x=if (show_x) element_text() else element_blank(),
            strip.background=if (show_strip) element_rect() else element_blank(),
            strip.text=if (show_strip) element_text() else element_blank())
    if (faceted) p <- p + facet_grid(~ unit_price_lab)
    p
  }

  # QALY: single panel
  d_qaly <- prep("Incremental QALY") |>
    filter(c_ctb == sel_price_vals[1])
  p_qaly <- mk(d_qaly, "Incremental\nQALY",
               show_x=FALSE, show_strip=FALSE, faceted=FALSE) +
    theme(axis.text.x=element_text()) +
    labs(subtitle=subtitle_str) + l_plot$standard_theme

  # Cost: faceted by price
  p_cost <- mk(prep("Incremental cost", 1e3), "Incremental cost\n(£000s)",
               show_x=FALSE, show_strip=TRUE)

  # ICER: faceted by price
  d_icer <- base |>
    transmute(start_num=start, test_2nd, c_ctb,
              inc_qaly=`Incremental QALY`,
              value=ICER / 1e3) |>
    group_by(c_ctb, test_2nd) |>
    mutate(prod=start_num * test_2nd / 100,
           qft_match=abs(prod - qft_uptake_pct) ==
                       min(abs(prod - qft_uptake_pct))) |>
    ungroup() |>
    mutate(unit_price_lab=factor(paste0("unit price=£", c_ctb),
             levels=paste0("unit price=£", sort(unique(c_ctb))))) |>
    filter(inc_qaly > 0.05,
           value > -20,
           value < 50)

  p_icer <- mk(d_icer, "ICER\n(£000s)",
               show_x=TRUE, show_strip=FALSE, hline=c(0,20)) +
    labs(caption=caption_str) + theme(plot.caption=element_text(size=12))

  library(patchwork)
  final <- (p_qaly / p_cost / p_icer) +
    plot_layout(guides="collect", heights=c(1, 1, 1)) &
    theme(legend.position="right",
      plot.subtitle=element_text(size=12),
      legend.text=element_text(size=12))

  print(final)

  if (save_flag) {
    f <- make_save_path(paste0("acceptrate_lines_3row_min",
                               min(sel_price_vals), "_max",
                               max(sel_price_vals), ".png"), l_files)
    dir.create(dirname(f), recursive=TRUE, showWarnings=FALSE)
    ggsave(f, final, width=38, height=26, units="cm")
    print(f)
  }
})