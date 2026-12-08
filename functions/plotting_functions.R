### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# PLOT DISCRETE heatmap of ICERs/cost. eff regions
# columns: unit price
# rows: metrics (NMB, cost, QALY, ICER)
# x: % return for 2nd test, y: % accept, fill: cost effectiveness
# ALL vars on one plot

fcn_main_plot_costeff_maps <- function(
    input_data=all_results_single_incremental_case,
    file_params=l_files,
    plot_params=l_plot,
    save_flag=F,
    sel_price_vals=NULL,
    n_disp_row=NULL,
    qaly_pps_thr=5e-5,
    incr_cost_thr=0.1,
    n_ppl_sim=1e4 ,
    wtp_val=2e4,
    qft_uptake_pct=NULL
  ) {

  # every nth value overlaid on plot
  if (is.null(n_disp_row)) { n_disp_row <- ifelse(min(input_data$start)==0.45,9,8) }
  if (is.null(sel_price_vals)) { sel_price_vals <- unique(input_data$c_ctb)[3:6+3] }
  
  # save_flag <- T
  all_sel_var_names <- paste0(c("NMB","increm_cost","QALY","ICER"),"_label")
  final_row_names <- c("NMB","increm. cost","increm. QALY","ICER")
  
  # unit prices to show
  # sel_price_vals <- unique(input_data$c_ctb)[3:6+3]
  
  # strings, settings
  
  
  safe_min <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) {NA_real_} else {min(x)}
}
  
  
  if (is.null(qft_uptake_pct)) {
    qft_uptake_pct <- with(input_data, min(start))
    # message(qft_uptake_pct)
  }

  # axes_breaks <- seq.default(qft_uptake_pct*100,100,by=10)
  axes_lim <- c(qft_uptake_pct*100-1,100)
  raw_breaks  <- scales::extended_breaks(n = 8)(c(qft_uptake_pct*100, 100))
  axes_breaks <- raw_breaks[raw_breaks >= axes_lim[1] & raw_breaks <= axes_lim[2]]  
  
  # we shld only look at cases where uptake is same or higher as for IGRA, ie there are QALY gains
  # input_data <- input_data |>
  #   filter(`Incremental QALY`>=0)

  fill_cols <- c(
    "QALY loss"="snow", # 1
    "QALY same,\ncost higher"="pink",  # 2
    "QALY same,\ncost same"="black", # 3
    "QALY same,\ncost lower"="lightblue", # 4
    "QALY gain,\nICER>£20k"="red",      # 5
    "QALY gain,\nICER≤£20k"="lightgreen", # 6
    "QALY gain,\ncost saving"="steelblue") # 7
  
  
  # title_str <- paste0(sel_var_string, ": C-Tb vs IGRA")
  subtitle_str <- paste0("━━ final uptake same as IGRA (",qft_uptake_pct*100,"%). ",
                         "● both return (",round(sqrt(qft_uptake_pct)*100,1),
                          "%) and treatment acceptance (",
                          round(sqrt(qft_uptake_pct)*100,1),"%) same as for IGRA")
  caption_string <- paste0(
                  "Thresholds (per capita): QALY gain/loss=",qaly_pps_thr,
                  ", increm. cost gain/loss=£",
                  incr_cost_thr)
  
  # create dataframe
  # all_data <- input_data |>
  #   mutate(start=start*100, test_2nd=test_2nd*100) |>
  #   group_by(start) |>
  #   mutate(start_num=start,start=paste0(start,"%"),
  #          label_text=case_when(
  #            # qaly loss
  #            `Incremental QALY`/n_ppl_sim < -qaly_pps_thr ~ names(fill_cols)[1], # -qaly_pps_thr
  #            # qaly same, cost higher
  #            `Incremental cost`/n_ppl_sim > incr_cost_thr & 
  #              abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[2],
  #            # qaly same, cost same
  #            abs(`Incremental cost`/n_ppl_sim) < incr_cost_thr &
  #              abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[3],
  #            # QALY SAME, cost lower
  #            abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr &  #
  #              `Incremental cost`/n_ppl_sim < -incr_cost_thr ~ names(fill_cols)[4],
  #            # QALY gain, not cost eff
  #            ICER > wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
  #              `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[5],
  #            # qaly gain, cost effective, positive cost
  #            ICER > 0 & ICER <= wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
  #              `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[6],
  #            # qaly gain, net cost saving
  #            `Incremental cost`/n_ppl_sim < incr_cost_thr & 
  #              `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[7] ) ) |>
  #   group_by(label_text) |>
  #   mutate(row_id=row_number(),
  #          label_flag=(label_text %in% names(fill_cols)[c(4:7)]) & 
  #             (round(start_num) %% n_disp_row==0) & 
  #             (round(test_2nd) %% n_disp_row == 0) & 
  #             test_2nd<axes_lim[2] & start_num<axes_lim[2]  ) |>
  #   group_by(start_num) |>
  #   mutate(label_min_qaly=safe_min(`Incremental QALY`[`Incremental QALY`>0]),
  #           label_min_qaly=`Incremental QALY`==label_min_qaly & 
  #             (round(start_num) %% n_disp_row == 0) & 
  #             start_num<axes_lim[2] & start_num>(axes_lim[1]+4) & 
  #             label_text %in% names(fill_cols)[2:4],
  #             # label_min_qaly_ind=min(test_2nd[label_min_qaly]),
  #             label_min_qaly_ind=safe_min(test_2nd[label_min_qaly]),
  #             # label_flag_min_ind=min(test_2nd[label_flag])    
  #             label_flag_min_ind=safe_min(test_2nd[label_flag])
  #     ) |>
  #   ungroup() |>
  #   mutate(sparse_flag=(test_2nd == label_flag_min_ind) & 
  #         abs(test_2nd-label_min_qaly_ind)<5,
  #     both_label_cons=(label_flag & !sparse_flag) | label_min_qaly,
  #     ICER_k=ifelse(abs(ICER/1e3)>10,round(ICER/1e3),round(ICER/1e3,1)),
  #     ICER_label=ifelse(both_label_cons, paste0(as.character(ICER_k),"k"),""),
  #     ICER_label=ifelse( both_label_cons & ICER<0,"<0",ICER_label),
  #     QALY_label=ifelse( both_label_cons, as.character(round(`Incremental QALY`,1)),""),
  #     NMB_label=ifelse(both_label_cons, paste0(round(inb/1e3),"k"),""), # inb>=0 &   
  #     increm_cost_label=ifelse(both_label_cons, paste0(round(`Incremental cost`/1e3),"k"),""),
  #     unit_price_lab=factor(paste0("unit price=£",c_ctb),
  #                    levels=paste0("unit price=£",unique(.data$c_ctb))) ) |>
  #     filter(c_ctb %in% sel_price_vals ) # c(seq.default(8,20,4),14)
  all_data <- input_data |>
  mutate(start=start*100, test_2nd=test_2nd*100) |>
  group_by(start) |>
  mutate(start_num=start, start=paste0(start,"%"),
         label_text=case_when(
           `Incremental QALY`/n_ppl_sim < -qaly_pps_thr ~ names(fill_cols)[1],
           `Incremental cost`/n_ppl_sim > incr_cost_thr &
             abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[2],
           abs(`Incremental cost`/n_ppl_sim) < incr_cost_thr &
             abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[3],
           abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr &
             `Incremental cost`/n_ppl_sim < -incr_cost_thr ~ names(fill_cols)[4],
           ICER > wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr &
             `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[5],
           ICER > 0 & ICER <= wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr &
             `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[6],
           `Incremental cost`/n_ppl_sim < incr_cost_thr &
             `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[7] )) |>
  ungroup() |>
  # NEW: rank-based grid position, invariant to the actual starting offset
  mutate(start_idx = dense_rank(start_num),
         test_idx  = dense_rank(test_2nd)) |>
  group_by(label_text) |>
  mutate(row_id=row_number(),
         label_flag=(label_text %in% names(fill_cols)[c(4:7)]) &
           (start_idx %% n_disp_row == 0) &
           (test_idx  %% n_disp_row == 0) &
           test_2nd<axes_lim[2] & start_num<axes_lim[2]) |>
  group_by(start_num) |>
  mutate(label_min_qaly=safe_min(`Incremental QALY`[`Incremental QALY`>0]),
         label_min_qaly=`Incremental QALY`==label_min_qaly &
           (start_idx %% n_disp_row == 0) &
           start_num<axes_lim[2] & start_num>(axes_lim[1]+4) &
           label_text %in% names(fill_cols)[2:4],
         label_min_qaly_ind=safe_min(test_2nd[label_min_qaly]),
         label_flag_min_ind=safe_min(test_2nd[label_flag])
  ) |>
  ungroup() |>
  mutate(sparse_flag=(test_2nd == label_flag_min_ind) &
           abs(test_2nd-label_min_qaly_ind)<5,
         both_label_cons=(label_flag & !sparse_flag) | label_min_qaly,
         ICER_k=ifelse(abs(ICER/1e3)>10,round(ICER/1e3),round(ICER/1e3,1)),
         ICER_label=ifelse(both_label_cons, paste0(as.character(ICER_k),"k"),""),
         ICER_label=ifelse(both_label_cons & ICER<0,"<0",ICER_label),
         QALY_label=ifelse(both_label_cons, as.character(round(`Incremental QALY`,1)),""),
         NMB_label=ifelse(both_label_cons, paste0(round(inb/1e3),"k"),""),
         increm_cost_label=ifelse(both_label_cons, paste0(round(`Incremental cost`/1e3),"k"),""),
         unit_price_lab=factor(paste0("unit price=£",c_ctb),
                                levels=paste0("unit price=£",unique(.data$c_ctb)))) |>
  filter(c_ctb %in% sel_price_vals)
  
levels(all_data$label_text) <- names(fill_cols)
# View(all_data |> filter(`Incremental QALY`>0 & ICER<2e4) )

df_plot <- all_data |>
    filter( (start_num >= axes_lim[1] & start_num <= axes_lim[2]) & 
            (test_2nd >= axes_lim[1] & test_2nd <= axes_lim[2]) ) |>
    pivot_longer(cols=all_of(all_sel_var_names),
                names_to="sel_var_name",values_to="sel_var_lab") |>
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
        .default=sel_var_name),
      sel_var_name=factor(gsub("_label","",sel_var_name),
                          levels=final_row_names ) )
# View(df_plot)

# PLOT
p <- df_plot |>
ggplot(aes(x=test_2nd,y=start_num)) +
    facet_grid(sel_var_name~unit_price_lab,scale="free_y") +
    geom_tile(aes(fill=label_text),linewidth=0.1,alpha=1/2) +
    scale_fill_manual(values=fill_cols) +
    # IGRA uptake rate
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
    theme_bw() + plot_params$standard_theme +
    theme(plot.caption=element_text(size=12), # color="red",
          axis.text.x=element_text(angle=0), 
          legend.key=element_rect(colour="black",linewidth=0.2),
          # legend.box.background=element_rect(color="black",linewidth=0.3),
          legend.text=element_text(size=16), legend.position="top") +
    guides(fill=guide_legend(nrow=1)) # ,alpha="none"
  print(p)


if (save_flag) {
  price_range <- paste0(paste(c("min","max"),range(sel_price_vals),sep=""),collapse="_")
  filename <- paste0("test2return_treatm_acc_plane_ALLVAR_",price_range,".png")
  f <- make_save_path(filename=filename,
            file_params) # , include_file_sub=F
  print(f)
  dir.create(dirname(f), recursive=T, showWarnings=F)
  ggsave(filename=f, plot=p, width=38, height=28, units="cm")
  
}
    
}


### ### ### ### ### ### ### ### ### ### ### ### ### ### ###  
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# plot with paths across different regimes

fcn_cost_effness_path <- function(input_data=all_results_single_incremental_case,
                                  file_params=l_files,
                                  plot_params=l_plot,
                                  save_flag       =FALSE,
                                  sel_unit_price  =18,
                                  all_sel_var_names=c("NMB", "increm_cost", "QALY", "ICER"),
                                  qaly_pps_thr    =5e-5,
                                  incr_cost_thr   =0.1,
                                  qft_uptake_pct  =NULL,
                                  wtp_val         =2e4,
                                  n_disp_row      =5,
                                  axes_breaks     =seq.default(floor(qft_uptake_pct / 5) * 5,
                                                                 100, 10),
                                  axes_lim        =c(qft_uptake_pct - 1, 95),
                                  n_ppl_sim       =1e4,
                                  # scenario starting coordinates -- anchored ON the grey
                                  # equivalence curve y = qft_uptake_pct*100/x by default,
                                  # so they auto-adjust whenever qft_uptake_pct changes
                                  sc1_x=sqrt(qft_uptake_pct * 100),           # self-intersect pt
                                  sc1_y=sqrt(qft_uptake_pct * 100),
                                  sc1_step1=3,    # diagonal distance: point1 -> point2
                                  sc1_step2=8,    # diagonal distance: point1 -> point3
                                  sc2_x=81,                                   # pick x freely
                                  sc2_y=(qft_uptake_pct * 100) / sc2_x,       # y snapped to curve
                                  sc2_step1=12.5,
                                  sc2_step2=26,
                                  sc3_y=90,                                   # pick y freely
                                  sc3_x=(qft_uptake_pct * 100) / sc3_y,       # x snapped to curve
                                  sc3_step1=10,   # horizontal distance: point1 -> point2
                                  sc3_step2=30) { # horizontal distance: point1 -> point3

  all_sel_var_names <- paste0(all_sel_var_names, "_label")

  
  if (is.null(qft_uptake_pct)) {
    qft_uptake_pct <- with(input_data, min(start))*100
  }
  
  subtitle_str <- paste0(
    "\u2501\u2501 final uptake same as IGRA (45%). ",
    "\u25CF both return (67%) and treatment acceptance (67%) same as for IGRA")

  fill_cols <- c(
    "QALY loss"             ="snow",
    "QALY same,\ncost higher"="pink",
    "QALY same,\ncost same"  ="black",
    "QALY same,\ncost lower" ="lightblue",
    "QALY gain,\nICER>\u00A320k" ="red",
    "QALY gain,\nICER\u2264\u00A320k" ="lightgreen",
    "QALY gain,\ncost saving"="steelblue")

  # filter to non-negative QALY

  input_data <- input_data |>
    filter(`Incremental QALY` >= 0)

  # --- build plotting data ---
  all_data <- input_data |>
    mutate(start=start * 100, test_2nd=test_2nd * 100) |>
    group_by(start) |>
    mutate(
      start_num =start,
      start     =paste0(start, "%"),
      label_text=case_when(
        `Incremental QALY` / n_ppl_sim < -qaly_pps_thr ~ names(fill_cols)[1],
        `Incremental cost` / n_ppl_sim > incr_cost_thr &
          abs(`Incremental QALY` / n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[2],
        abs(`Incremental cost` / n_ppl_sim) < incr_cost_thr &
          abs(`Incremental QALY` / n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[3],
        abs(`Incremental QALY` / n_ppl_sim) < qaly_pps_thr &
          `Incremental cost` / n_ppl_sim < -incr_cost_thr ~ names(fill_cols)[4],
        ICER > wtp_val & `Incremental cost` / n_ppl_sim > incr_cost_thr &
          `Incremental QALY` / n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[5],
        ICER > 0 & ICER <= wtp_val & `Incremental cost` / n_ppl_sim > incr_cost_thr &
          `Incremental QALY` / n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[6],
        `Incremental cost` / n_ppl_sim < incr_cost_thr &
          `Incremental QALY` / n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[7])) |>
    group_by(label_text) |>
    mutate(
      row_id    =row_number(),
      label_flag=(label_text %in% names(fill_cols)[c(4:7)]) &
        (round(start_num) %% n_disp_row == 0) &
        (round(test_2nd) %% n_disp_row == 0) &
        test_2nd < axes_lim[2] & start_num < axes_lim[2]) |>
    group_by(start_num) |>
    mutate(
      label_min_qaly=if (any(`Incremental QALY` > 0)) {
        min(`Incremental QALY`[`Incremental QALY` > 0])
      } else { NA },
      label_min_qaly=`Incremental QALY` == label_min_qaly &
        (round(start_num) %% n_disp_row == 0) &
        label_text %in% names(fill_cols)[2:4] &
        test_2nd < axes_lim[2] & start_num < axes_lim[2],
      label_min_qaly_ind=if (any(!is.na(test_2nd[label_min_qaly]))) {
        min(test_2nd[label_min_qaly], na.rm=TRUE)
      } else { NA_real_ },
      label_flag_min_ind=if (any(!is.na(test_2nd[label_flag]))) {
        min(test_2nd[label_flag], na.rm=TRUE)
      } else { NA_real_ }) |>
    ungroup() |>
    mutate(
      sparse_flag=(test_2nd == label_flag_min_ind) &
        abs(test_2nd - label_min_qaly_ind) < 3,
      truth_crit =(label_flag & !sparse_flag) | label_min_qaly,
      ICER_k     =ifelse(abs(ICER / 1e3) > 10,
                            round(ICER / 1e3), round(ICER / 1e3, 1)),
      ICER_label =ifelse(truth_crit, paste0(as.character(ICER_k), "k"), ""),
      ICER_label =ifelse((truth_crit) & ICER < 0, "<0", ICER_label),
      QALY_label =ifelse(truth_crit,
                            as.character(round(`Incremental QALY`, 1)), ""),
      NMB_label  =ifelse(truth_crit, paste0(round(inb / 1e3), "k"), ""),
      increm_cost_label=ifelse(truth_crit,
                                  paste0(round(`Incremental cost` / 1e3), "k"), ""),
      unit_price_lab=factor(paste0("unit price=\u00A3", c_ctb),
                              levels=paste0("unit price=\u00A3", unique(.data$c_ctb)))) |>
    filter(c_ctb %in% sel_unit_price)

  levels(all_data$label_text) <- names(fill_cols)

  # --- plot ---
  p <- all_data |>
    filter((start_num >= axes_lim[1] & start_num <= axes_lim[2]) &
             (test_2nd >= axes_lim[1] & test_2nd <= axes_lim[2])) |>
    pivot_longer(cols=all_of(all_sel_var_names),
                 names_to="sel_var_name", values_to="sel_var_lab") |>
    mutate(
      text_highlight=case_when(
        (grepl("ICER", sel_var_name) & ICER > 2e4) |
          (grepl("QALY", sel_var_name) & `Incremental QALY` < 0) |
          (grepl("NMB", sel_var_name) & inb < 0) ~ "red",
        (grepl("cost", sel_var_name) & `Incremental cost` < 0) |
          (grepl("ICER", sel_var_name) & ICER < 0) ~ "blue",
        .default="black"),
      sel_var_name=factor(gsub("_label", "", sel_var_name),
                            levels=gsub("_label", "", all_sel_var_names))) |>
    filter(grepl("QALY|increm", sel_var_name)) |>
    mutate(
      sel_var_name=gsub("QALY", "incremental QALY ",
                          gsub("increm_", "incremental ", sel_var_name)),
      sel_var_lab =gsub("QALY", "incremental QALY ",
                          gsub("increm_", "incremental ", sel_var_lab))) |>
ggplot(aes(x=test_2nd, y=start_num)) +
    facet_wrap(~sel_var_name, nrow=1) +
    geom_tile(aes(fill=label_text), alpha=1/2, linewidth=0.1) +
    scale_fill_manual(values=fill_cols) +
    stat_function(fun=function(x) qft_uptake_pct * 100 / x, alpha=2/3) +
    ### SCENARIO 1 (DIAGONAL) ###
    # label
    annotate("text", x=sc1_x - 6, y=sc1_y,
             label="Scenario 1", size=5) +
    # 1/1 start
    annotate(geom="point", x=sc1_x, y=sc1_y,
             size=4, color="grey30") +
    annotate("segment",
             x=sc1_x, y=sc1_y,
             xend=sc1_x + sc1_step1 - 1, yend=sc1_y + sc1_step1 - 1,
             size=1, arrow=arrow(length=unit(0.25, "cm")), alpha=1/2) +
    # 1/2
    annotate(geom="point",
             x=sc1_x + sc1_step1, y=sc1_y + sc1_step1,
             shape=21, color="blue", alpha=0.6, size=11, stroke=2) +
    annotate("segment",
             x=sc1_x + sc1_step1 + 1, y=sc1_y + sc1_step1 + 1,
             xend=sc1_x + sc1_step2 - 1, yend=sc1_y + sc1_step2 - 1,
             size=1, arrow=arrow(length=unit(0.25, "cm")), alpha=1/2) +
    # 1/3
    annotate(geom="point",
             x=sc1_x + sc1_step2, y=sc1_y + sc1_step2,
             shape=21, color="darkgreen", alpha=0.6, size=11, stroke=2) +
    ### SCENARIO 2 (VERTICAL) ###
    # 2/1 start
    annotate(geom="point", x=sc2_x, y=sc2_y,
             shape=21, alpha=1/2, size=11, stroke=2) +
    annotate("text", x=sc2_x - 7, y=sc2_y,
             label="Scenario 2", size=5) +
    annotate("segment",
             x=sc2_x, y=sc2_y + 1.5,
             xend=sc2_x, yend=sc2_y + sc2_step1,
             size=1, arrow=arrow(length=unit(0.25, "cm")), alpha=1/2) +
    # 2/2
    annotate(geom="point",
             x=sc2_x, y=sc2_y + sc2_step1+2.5,
             shape=21, alpha=1/2, size=11, color="red", stroke=2) +
    annotate("segment",
             x=sc2_x, y=sc2_y + sc2_step1+2.5+1.5,
             xend=sc2_x, yend=sc2_y + sc2_step2,
             size=1, arrow=arrow(length=unit(0.25, "cm")), alpha=1/2) +
    # 2/3
    annotate(geom="point",
             x=sc2_x, y=sc2_y+sc2_step2+1.5,
             shape=21, alpha=1/2, size=11, color="darkgreen", stroke=2) +
    ### SCENARIO 3 (HORIZONTAL) ###
    # 3/1 start
    annotate(geom="point", x=sc3_x, y=sc3_y,
             shape=21, alpha=1/2, size=11, stroke=2) +
    annotate("text", x=sc3_x, y=sc3_y + 3,
             label="Scenario 3", size=5) +
    annotate("segment",
             x=sc3_x + 2, y=sc3_y,
             xend=sc3_x + sc3_step1 - 1.5, yend=sc3_y,
             size=1, arrow=arrow(length=unit(0.25, "cm")), alpha=1/2) +
    # 3/2
    annotate(geom="point",
             x=sc3_x + sc3_step1, y=sc3_y,
             shape=21, alpha=1/2, size=11, color="blue", stroke=2) +
    annotate("segment",
             x=sc3_x + sc3_step1 + 1.5, y=sc3_y,
             xend=sc3_x + sc3_step2 - 1.5, yend=sc3_y,
             size=1, arrow=arrow(length=unit(0.25, "cm")), alpha=1/2) +
    # 3/3
    annotate(geom="point",
             x=sc3_x + sc3_step2, y=sc3_y,
             shape=21, alpha=1/2, size=11, color="darkgreen", stroke=2) +
    # LABELS
    geom_text(aes(label=sel_var_lab, color=I(text_highlight), size=4),
              show.legend=FALSE) +
    ### AXES ###
    scale_x_continuous(limits=axes_lim + 1, breaks=axes_breaks,
                       expand=expansion(0.01)) +
    scale_y_continuous(limits=axes_lim + 1, breaks=axes_breaks,
                       expand=expansion(0.01)) +
    labs(x   ="% return for 2nd C-Tb test",
         y   ="% accept treatment (if test +ve)",
         fill="",
         caption=paste0("C-Tb unit price \u00A3", sel_unit_price)) +
    theme_bw() + plot_params$standard_theme +
    theme(plot.caption =element_text(size=12),
          axis.text.x  =element_text(angle=0),
          legend.key    =element_rect(colour="black", linewidth=0.2),
          legend.text   =element_text(size=16),
          legend.position="top") +
    guides(fill=guide_legend(nrow=1))

  print(p)

  # --- save ---
  if (save_flag) {
    f <- make_save_path(
      paste0("test2return_treatm_acc_plane_ALLVAR_SEL_UNITPR",
             sel_unit_price, ".png"), file_params)
    dir.create(dirname(f), recursive=TRUE, showWarnings=FALSE)
    ggsave(f, width=38, height=20, units="cm")
    print(f)
  }

  invisible(p)
}


### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# continuous heatmap ALL VARIABLES
# SI FIGURE 1

# PLOT continuous heatmap of ICERs/Increm QALY/NMB/Increm cost
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness


fcn_plot_test2return_treatm_acc_plane_cont_col_ALL_VARS_min <- function(
  input_data=all_results_single_incremental_case,
  save_flag=F,
  sel_price_vals=NULL,
  qaly_pps_thr=1e-4,
  incr_cost_thr=0.1,
  all_sel_vars=c("NMB_label","cost_label","QALY_label","ICER_label"),
  n_ppl_sim=1e4,
  qft_uptake_pct=NULL,
  wtp_val=2e4,
  n_disp_row=NULL, # ifelse(min(input_data$start)==0.45,9,5),
  axes_breaks=NULL, # seq.default(qft_uptake_pct,100,10),
  axes_lim=NULL # c(qft_uptake_pct-1,99)
  ) {

  
  list_plot <- list()
  
  # only look at cases where uptake is same or higher as for IGRA, ie there are QALY gains
  #   input_data <- input_data |>
  #     filter(`Incremental QALY`>=0)

  if (is.null(sel_price_vals)) {
      sel_price_vals <- unique(input_data$c_ctb)[3:6]
  }
  
    # compute data-dependent defaults if not supplied
  if (is.null(qft_uptake_pct)) {
    qft_uptake_pct <- with(input_data, min(start)) * 100
  }
  if (is.null(n_disp_row)) {
    n_disp_row <- ifelse(min(input_data$start) == 0.45, 9, 5)
  }
  # if (is.null(axes_breaks)) {
  #   axes_breaks <- seq.default(qft_uptake_pct, 100, 10)
  # }
  if (is.null(axes_breaks)) {
  axes_breaks <- seq.default(ceiling(qft_uptake_pct / 10) * 10, 100, 10)
}
  if (is.null(axes_lim)) {
    axes_lim <- c(qft_uptake_pct - 1, 99)
  }
  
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
    qft_uptake_pct <- with(input_data,min(start))*100
    
    
    title_str <- paste0("C-Tb vs IGRA: NMB (thousand £), incremental cost (thousand £)\n",
                        "incremental QALYs, ICER (thousand £)")
    subtitle_str <- paste0("━━ final uptake same as for IGRA (",qft_uptake_pct,"%). ",
                         "● both return (",round(sqrt(qft_uptake_pct/100)*100,1),
                          "%) and treatment acceptance (",
                          round(sqrt(qft_uptake_pct/100)*100,1),"%) same as for IGRA")
    # "QFT treatment uptake=45%=(67% return rate) x (67% treatment acceptance)"
    caption_string <- paste0("QALY gain/loss threshold=",qaly_pps_thr,
           ", increm. cost gain/loss threshold=£",incr_cost_thr," (per capita)")
    
    
    fill_cols <- c(
      "QALY loss"="snow", # 1
      "QALY same,\ncost higher"="pink",  # 2
      "QALY same,\ncost same"="black", # 3
      "QALY same,\ncost lower"="lightblue", # 4
      "QALY gain,\nICER>£20k"="red",      # 5
      "QALY gain,\nICER≤£20k"="steelblue", # 6
      "QALY gain,\ncost saving"="lightgreen") # 7
    
    # create dataframe
    all_data <- input_data |>
      mutate(start=start*100, test_2nd=test_2nd*100) |>
      # filter( round(start) %in% sel_treatm_acc_vals ) |>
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
             unit_price_lab=factor(
               paste0("unit price=£",c_ctb),
               levels=paste0("unit price=£",
                  unique(.data$c_ctb)))  ) |>
      group_by(label_text) |>
      mutate(
        row_id=row_number(),
        label_flag=label_text %in% names(fill_cols)[c(2:7)] & 
          ( (round(start_num)-1) %% n_disp_row==0) & 
          ( (round(test_2nd)-1) %% n_disp_row == 0) & 
          test_2nd<axes_lim[2] & start_num<axes_lim[2]) |> 
      ungroup() |>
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
      ) |> 
      filter(c_ctb %in% sel_price_vals)
    levels(all_data$label_text) <- names(fill_cols)
    
    # PLOT
    list_plot[[k_sel_var_num]] <- all_data |>
      filter((start_num>=axes_lim[1] & start_num<=axes_lim[2]) & 
               (test_2nd>=axes_lim[1] & test_2nd<=axes_lim[2]) ) |>
      mutate(  text_highlight=case_when(
        (grepl("ICER",sel_var) & ICER>2e4) | 
          (grepl("QALY",sel_var) & `Incremental QALY`<0) |  
          (grepl("NMB",sel_var) & inb<0) |
          (grepl("cost",sel_var) & `Incremental cost`>0 & ICER>2e4)  ~ "red",
        (grepl("cost",sel_var) & `Incremental cost`<0) |
          (grepl("ICER",sel_var) & ICER<0) ~ "blue", .default="black") ) |>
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
      # IGRA uptake rate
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
  f <- make_save_path(paste0("test2return_treatm_acc_plane_cont_col_ALL_VARS_min",
                             min(sel_price_vals), "_max", max(sel_price_vals), ".png"), 
        l_files)
  dir.create(dirname(f), recursive=T, showWarnings=F)
  ggsave(f, width=38, height=28, units="cm")
  print(f)
}
  
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# SAME AS DISCRETE HEATMAP PLOT, BUT ONE CEA VARIABLE PER PLOT
# DISCRETE heatmap of ICERs/cost. eff regions
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness
# COLOR CODE by cost eff region

fcn_plot_test2return_treatm_acc_plane_SEP <- function(
  input_data=all_results_single_incremental_case,
  save_flag=F,
  sel_price_vals=NULL,
  qaly_pps_thr=1e-4,
  incr_cost_thr=0.1,
  all_sel_vars=c("NMB_label","QALY_label","ICER_label","increm_cost_label"),
  n_ppl_sim=1e4,
  qft_uptake_pct=NULL,
  wtp_val=2e4,
  n_disp_row=NULL,
  axes_breaks=NULL,
  axes_lim=NULL
  ){
  
  fill_cols <- c(
    "QALY loss"="snow", # 1
    "QALY same,\ncost higher"="pink",  # 2
    "QALY same,\ncost same"="black", # 3
    "QALY same,\ncost lower"="lightblue", # 4
    "QALY gain,\nICER>£20k"="red",      # 5
    "QALY gain,\nICER≤£20k"="lightgreen", # 6
    "QALY gain,\ncost saving"="steelblue") # 7
  
    safe_min <- function(x) { x <- x[!is.na(x)]; if (length(x) == 0) {NA_real_} else {min(x)} }
    if (is.null(sel_price_vals)) { sel_price_vals <- input_data$c_ctb[3:6] }
  
  for (sel_var in all_sel_vars) {
  
  sel_var_file <- gsub("_label","",sel_var)
  sel_var_string <- if (grepl("NMB", sel_var)) {"net monetary benefit (thousand £)"
  } else if (grepl("cost", sel_var)) { "incremental cost (thousand £)"
  } else if (grepl("QALY", sel_var)) { "QALY gains (per 10k ppl)"
  } else if (grepl("ICER", sel_var)) { "ICER (thousand £)"
  } else { gsub("_label", "", sel_var) }
  
  if (is.null(qft_uptake_pct)) {
    qft_uptake_pct <- with(input_data, min(start))
  }
  if (is.null(n_disp_row)) {
    n_disp_row <- ifelse(min(input_data$start) == 0.45, 9, 5)
  }
  if (is.null(axes_breaks)) {
    axes_breaks <- seq.default(ceiling(qft_uptake_pct*100/5)*5, 100, 10)
  }
  if (is.null(axes_lim)) {
    axes_lim <- c(floor(qft_uptake_pct*100/2.5)*2.5, 100)
  } 
  
  n_disp_row <- ifelse(min(input_data$start)==0.45,5,4)
  
  title_str <- paste0("C-Tb vs IGRA: ", sel_var_string)
  subtitle_str <- paste0("━━ final uptake same as IGRA (",
                         qft_uptake_pct*100,"%). ",
                         "● both return (", round(sqrt(qft_uptake_pct)*100,1),
                          "%) and treatment acceptance (",
                          round(sqrt(qft_uptake_pct)*100,1),"%) same as for IGRA")
  caption_string <- paste0(
                  "QALY gain/loss threshold=",qaly_pps_thr,
                  ", increm. cost gain/loss threshold=£",
                  incr_cost_thr," (per capita)")
  
  # create dataframe
  all_data <- input_data |> 
    filter(c_ctb %in% sel_price_vals) |>
      mutate(start=start*100, test_2nd=test_2nd*100) |>
    group_by(start) |>
    mutate(start_num=start,start=paste0(start,"%"),
      label_text=case_when(
        `Incremental QALY`/n_ppl_sim < -qaly_pps_thr ~ names(fill_cols)[1],
        `Incremental cost`/n_ppl_sim > incr_cost_thr & 
              abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[2],
        abs(`Incremental cost`/n_ppl_sim) < incr_cost_thr &
          abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr ~ names(fill_cols)[3],
        abs(`Incremental QALY`/n_ppl_sim) < qaly_pps_thr &
        `Incremental cost`/n_ppl_sim < -incr_cost_thr ~ names(fill_cols)[4],
        ICER > wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
          `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[5],
        ICER > 0 & ICER <= wtp_val & `Incremental cost`/n_ppl_sim > incr_cost_thr & 
              `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[6],
        `Incremental cost`/n_ppl_sim < incr_cost_thr & 
          `Incremental QALY`/n_ppl_sim > qaly_pps_thr ~ names(fill_cols)[7] ),
      unit_price_lab=factor(paste0("£",c_ctb),
                      levels=paste0("£",unique(.data$c_ctb))) ) |>
    ungroup() |>
    # NEW: rank-based grid position -- robust to non-round starting values
    mutate(start_idx=dense_rank(start_num), test_idx=dense_rank(test_2nd)) |>
  group_by(label_text) |>
    mutate(row_id=row_number(),
           label_flag=(label_text %in% names(fill_cols)[c(4:7)]) & 
             (start_idx %% n_disp_row==0) & 
             (test_idx %% n_disp_row == 0) & 
             test_2nd<axes_lim[2] & start_num<axes_lim[2]  ) |>
    group_by(start_num) |>
    mutate(label_min_qaly=if (any(`Incremental QALY`>0)) {
      min(`Incremental QALY`[`Incremental QALY` > 0])} else {NA},
      label_min_qaly=`Incremental QALY`==label_min_qaly & 
        (start_idx %% n_disp_row == 0) & label_text %in% names(fill_cols)[2:4] & 
        test_2nd<axes_lim[2] & start_num<axes_lim[2],
      label_min_qaly_ind=if (any(!is.na(test_2nd[label_min_qaly]))) {
        min(test_2nd[label_min_qaly], na.rm=T)} else {NA_real_},
      label_flag_min_ind=if (any(!is.na(test_2nd[label_flag]))) {
        min(test_2nd[label_flag],na.rm=T)} else {NA_real_} ) |>
    ungroup() |>
    mutate(
      sparse_flag=(test_2nd == label_flag_min_ind) & 
                  (abs(test_2nd-label_min_qaly_ind)<5),
      truth_crit=(label_flag & !sparse_flag) | (label_min_qaly  & !sparse_flag),
      ICER_k=ifelse(abs(ICER/1e3)>10,round(ICER/1e3),round(ICER/1e3,1)),
      ICER_label=ifelse(truth_crit, 
                        paste0(as.character(ICER_k),"k"),""),
      ICER_label=ifelse(ICER<0,"",ICER_label),
      QALY_label=ifelse(truth_crit,
                        as.character(round(`Incremental QALY`,1)),""),
      NMB_label=ifelse(truth_crit, paste0(round(inb/1e3),"k"),""),
      increm_cost_label=ifelse(truth_crit,
                          paste0(round(`Incremental cost`/1e3),"k"),""),
      unit_price_lab=factor(paste0("unit price=£",c_ctb),
                     levels=paste0("unit price=£",unique(.data$c_ctb))) )  
  levels(all_data$label_text) <- names(fill_cols)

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
  geom_text(aes(label=.data[[sel_var]],color=I(text_highlight) ),show.legend=F,size=3.5) + 
  geom_point(x=sqrt(qft_uptake_pct)*100,y=sqrt(qft_uptake_pct)*100,shape=19,
              alpha=1/2,size=5,show.legend=F,inherit.aes=F) +
  stat_function(fun=function(x) 100*(qft_uptake_pct*100)/x,alpha=2/3) +
  scale_x_continuous(breaks=axes_breaks,limits=axes_lim,expand=expansion(0.02)) +
  scale_y_continuous(breaks=axes_breaks,limits=axes_lim,expand=expansion(0.02)) +
  labs(x="% return for 2nd C-Tb test",y="% accept treatment (if test +ve)",
      fill="", title=title_str, subtitle=subtitle_str,
      caption=caption_string) +
  theme_bw() + l_plot$standard_theme +
  theme(plot.caption=element_text(size=12),
        legend.position="top",
        legend.key=element_rect(colour="black",size=0.2) ) +
    guides(fill=guide_legend(nrow=1))

if (save_flag) {
  f <- make_save_path(
    paste0("test2return_treatm_acc_plane_", sel_var_file,
           "_min", min(sel_price_vals), "_max", max(sel_price_vals), ".png"),
    l_files,
    include_file_sub=F)
  dir.create(dirname(f), recursive=T, showWarnings=F)
  ggsave(f, width=38, height=28, units="cm")
  print(f)
}
print(p)

  }
}