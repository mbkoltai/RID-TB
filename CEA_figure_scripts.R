# full CEA evaluation
simple_cea_flag=F
source("functions/cea_functions.R")
source("functions/plotting_functions.R")

# github repo of the script below: https://github.com/mbkoltai/RID-TB/
#
# repo of the underlying CEA model: https://github.com/juanvesga/cTB_cea_UK2026
# (there was a major update of this model in early 2026, 
#   the previous version is at https://github.com/juanvesga/cTB_cea_UK)

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###  
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###  
# MAIN ANALYSIS
# cascade parameters fixed for QFT, varying for C-Tb

source("functions/set_inputs.R")

# pick folder with data
l_files <- set_file_path(
  base_folder=c("IGRA_fixed_CTb_vary","QFT_fixed_CTb_vary")[1],
  # file        = "all_results_single_incremental_case.csv",
  uptakeval = c(0.174,0.25,0.45,0.64)[1],
  incr = c(0.01,0.02)[2], 
  negretrate = list(NULL, 0.5, 0)[[3]],
  pricemin=c(6,10,16,24,28)[3],
  pricemax=c(26,28,32,36)[3])

# read
all_results_single_incremental_case <- read_csv(l_files$file_path)
attr(all_results_single_incremental_case, "source_file") <- l_files$file_path

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# REL.SHIP btwn inb and ICER

if (F) {
with(
  subset(all_results_single_incremental_case,
         ICER >= quantile(ICER,0.025) & ICER <= quantile(ICER, 0.975) &
         inb  >= quantile(inb,0.025) & inb  <= quantile(inb, 0.975)),{
  plot(ICER/1e3, inb/1e3)
     abline(h=0, col="red")  # horizontal line at y=0
    abline(v=0, col="red")  }) # vertical line at x=0
}

# callback cost
# with(list(rpos=0.2,rret=sqrt(0.45),
#           ptest2_neg_CTb=21.6,
#           punit_QFT=26.5,pcallback=6.9,
#           ptest2_pos_QFT=42.5,ptest2_pos_CTb=57.4),
#   punit_QFT + (1-rpos)*pcallback + rret*rpos*ptest2_pos_QFT - 
#   rret*(rpos*ptest2_pos_CTb + (1-rpos)*ptest2_neg_CTb) 
#   )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# PLOT DISCRETE heatmap of ICERs/cost. eff regions
# columns: unit price
# rows: metrics (NMB, cost, QALY, ICER)
# x: % return for 2nd test, y: % accept, fill: cost effectiveness
# ALL vars on one plot

fcn_main_plot_costeff_maps(
  input_data = all_results_single_incremental_case,
  save_flag=T,
  # qaly_pps_thr = 5e-5, # these are default vals
  # incr_cost_thr = 0.1,
  # n_ppl_sim = 1e4 ,
  # wtp_val = 2e4,
  # every nth value overlaid on plot
  n_disp_row = ifelse(min(all_results_single_incremental_case$start)==0.45,9,8),
  sel_price_vals = unique(all_results_single_incremental_case$c_ctb)[2:6] # +2
)

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# THIS CREATES FIGURE 4 OF THE PAPER, WHERE WE SHOW 
# 3 HYPOTHETICAL SCENARIOS OF IMPROVING CASCADE PARAMETERS, 
# STARTING FROM DIFFERENT INITIAL VALUES
#
# PLOT DISCRETE heatmap of ICERs/cost. eff regions
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness
# FOR SELECTED UNIT PRICE and METRICS (increm QALY, cost)

fcn_cost_effness_path(
  input_data = all_results_single_incremental_case,
  save_flag  = T,
  sc1_step1  = 4,
  sc1_step2  = 14,
  sc2_x      = 65,
  sc2_step1  = 5,
  sc2_step2  = 27.5,
  sc3_y=85,
  sc3_step1=8, sc3_step2=25,
  sel_unit_price = 18)

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# continuous heatmap ALL VARIABLES
# SI FIGURE 1

# PLOT continuous heatmap of ICERs/Increm QALY/NMB/Increm cost
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness

fcn_plot_test2return_treatm_acc_plane_cont_col_ALL_VARS_min(
    # input_data = all_results_single_incremental_case,
    save_flag = T,
    input_data = all_results_single_incremental_case,
    sel_price_vals = unique(all_results_single_incremental_case$c_ctb)[2:5] # +3
  )

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# SAME AS DISCRETE HEATMAP PLOT, BUT ONE CEA VARIABLE PER PLOT
# DISCRETE heatmap of ICERs/cost. eff regions
# panels: unit price
# x: % return for 2nd test, y: % accept, fill: cost effectiveness
# COLOR CODE by cost eff region

fcn_plot_test2return_treatm_acc_plane_SEP(
    save_flag = F,
    all_sel_vars = c("NMB_label","QALY_label","ICER_label","increm_cost_label"),
    input_data = all_results_single_incremental_case,
    sel_price_vals = unique(all_results_single_incremental_case$c_ctb)[2:5])

