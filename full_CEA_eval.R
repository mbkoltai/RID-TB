# full CEA evaluation

source("functions/cea_functions.R")

# compared to no intervention
all_results_single_base_case <- read_csv(
  "output/juan_cea_model/results_2025_09_13/all_results_single_base_case.csv" )

# PLOT
library(ggnewscale)  # for multiple fill scales

# render
with(list( all_data=all_results_single_base_case %>%
  select(p_2ndTest,p_start,INB,ICER) %>%
  filter(p_2ndTest>=0.5 & p_start >=0.5) %>%
  pivot_longer(cols=c(INB, ICER), names_to="metric", values_to="value") ),{
  
  summary_df <- all_data %>% group_by(metric) %>%
  reframe(min_val=min(value), # ifelse(metric == "ICER", min(value), NA_real_),
          max_val=max(value), # ifelse(metric == "INB", max(value), NA_real_),
          median_val=median(value),
    p_start_min=unique(p_start[which.min(value)]),
    p_start_max=unique(p_start[which.max(value)]),
    p_start_med=unique(p_start[which.min(abs(value - median(value)))]),
    p_2ndTest_min=unique(p_2ndTest[which.min(value)]),
    p_2ndTest_max=unique(p_2ndTest[which.max(value)]),
    p_2ndTest_med=unique(p_2ndTest[which.min(abs(value - median(value)))])
      ) %>% distinct() %>%
  pivot_longer(!metric,names_to="var_name") %>%
  mutate(stat_type=case_when(
            grepl("min",var_name) ~ "min",
            grepl("max",var_name) ~ "max",
            grepl("med",var_name) ~ "median" ),
    var_name=case_when(grepl("p_start",var_name) ~ "p_start",
                  grepl("p_2ndTest",var_name) ~ "p_2ndTest",
                  .default="value") ) %>%
  pivot_wider(names_from="var_name") %>%
    mutate(value_str=paste0(round(value/1e3,1),"k"))
  
  all_data %>%
ggplot(aes(x=p_start, y=factor(p_2ndTest))) +
  facet_wrap(~metric, scales="free") +
  # INB tiles
    # INB tiles
  geom_tile(data=. %>% filter(metric == "INB"),
            aes(fill=value), color="white", size=0.3) +
  scale_fill_gradient(low="white", high="steelblue", name="INB") +
  new_scale_fill() +
  # ICER tiles
  geom_tile(data=. %>% filter(metric == "ICER"),
            aes(fill=value), color="white", size=0.3) +
  scale_fill_gradient(low="white", high="orange", name="ICER") +
  # red border for ICER <= 30000 with legend
  geom_tile(data=. %>% filter(metric == "ICER" & value <= 30000),
            aes(x=p_start, y=factor(p_2ndTest), color="ICER ≤ 30k"),
            fill=NA, linewidth=1/4, show.legend=T,alpha=1/3) +
  # min, max, median
    geom_point(data=summary_df, 
           aes(x=p_start, y=factor(p_2ndTest), shape=stat_type), 
           color="black", size=4,alpha=2/3) +
    # Labels showing the values
    geom_text(data=summary_df, aes(x=p_start, y=factor(p_2ndTest), label=value_str, 
              vjust=case_when(stat_type=="min" ~ -0.5*ifelse(grepl("ICER",metric),-1.5,1), 
                      grepl("max",stat_type) ~ 1.5*ifelse(grepl("ICER",metric),-0.6,1), T~1.75),
              hjust=case_when(stat_type=="min"~ -1*ifelse(grepl("ICER",metric),-1.3,1/6), 
                                stat_type=="max" ~ 1*ifelse(grepl("ICER",metric),-1/5,1), T~0.5) ), 
          size=6, color="black") + # 
    # Shape legend
  scale_shape_manual(values=c(min=17, max=15, median=16), name="") +
  scale_color_manual(name="ICER threshold",values=c("ICER ≤ 30k"="red")) +
  scale_x_continuous(breaks=seq.default(0.45,1,0.05),expand=expansion(0.03)) + # 
  scale_y_discrete(breaks=show_every_nth(n=5),expand=expansion(0.03)) + # 
  labs(x="start treatment",y="return for 2nd test",fill="ICER") +
  theme_bw() + standard_theme
})

# SAVE
if (F) {
  ggsave("output/full_CEA/ICER_INB.png", width=38,height=22,units="cm")
}

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# C-Tb compared to QFT

all_results_single_incremental_case <- read_csv(
  "output/juan_cea_model/results_2025_09_13/all_results_single_incremental_case.csv")

# REL.SHIP btwn INB and ICER
with(
  subset(all_results_single_incremental_case,
         ICER >= quantile(ICER, 0.025) & ICER <= quantile(ICER, 0.975) &
         INB  >= quantile(INB, 0.025) & INB  <= quantile(INB, 0.975)),{
  plot(ICER, INB)
     abline(h=0, col="red")  # horizontal line at y=0
    abline(v=0, col="red")  # vertical line at x=0
})

# PLOT
with(list(all_data=all_results_single_incremental_case %>%
  select(p_2ndTest, p_start, ICER, `Incremental QALY`, `Incremental cost`) %>%
  mutate( ICER_sign_pattern=case_when(
      ICER > 0 & `Incremental cost` > 0 & `Incremental QALY` > 0 ~ "ICER>0, cost>0, QALY>0",
      ICER < 0 & `Incremental cost` > 0 & `Incremental QALY` < 0 ~ "ICER<0, cost>0, QALY<0",
      ICER > 0 & `Incremental cost` < 0 & `Incremental QALY` < 0 ~ "ICER>0, cost<0, QALY<0" )   ) ), {
  
  label_positions <- all_results_single_incremental_case %>%
  select(p_2ndTest, p_start, ICER, `Incremental QALY`, `Incremental cost`) %>%
  mutate(ICER_sign_pattern=case_when(
    ICER > 0 & `Incremental cost` > 0 & `Incremental QALY` > 0 ~ "ICER>0, cost>0, QALY>0",
    ICER < 0 & `Incremental cost` > 0 & `Incremental QALY` < 0 ~ "ICER<0, cost>0, QALY<0",
    ICER > 0 & `Incremental cost` < 0 & `Incremental QALY` < 0 ~ "ICER>0, cost<0, QALY<0"  )) %>%
  group_by(ICER_sign_pattern) %>%
  summarise(    x_mid=mean(p_start*100),
    y_mid=mean(p_2ndTest*100) )  %>%
  mutate(label_text=case_when(
      ICER_sign_pattern == "ICER>0, cost>0, QALY>0" ~ "higher cost,\nnet health gain,\ncost effective: NO",
      ICER_sign_pattern == "ICER<0, cost>0, QALY<0" ~ "higher cost,\nnet health loss,\ncost effective: NA",
      ICER_sign_pattern == "ICER>0, cost<0, QALY<0" ~ "lower cost,\nnet health loss,\ncost effective: NA"    ))
        
  all_data %>% # filter(!is.na(ICER_sign_pattern))  %>%
ggplot(aes(x=p_start*100, y=factor(p_2ndTest*100))) +
  geom_tile(aes(fill=ICER_sign_pattern), alpha=2/3, color="white", size=0.3) +
  scale_fill_manual(values=c( "ICER>0, cost>0, QALY>0"="steelblue",
    "ICER<0, cost>0, QALY<0"="lightgrey",
    "ICER>0, cost<0, QALY<0"="darkgrey" )) +
  geom_text(data=label_positions,aes(x=x_mid, y=y_mid, label=label_text),
    inherit.aes=F,color="black",size=8,lineheight=0.9 )  +
    scale_x_continuous(expand=expansion(0.03)) +
  scale_y_discrete(breaks=show_every_nth(n=5),expand=expansion(0.03)) + #
  ggtitle("C-Tb vs QFT ICER comparison") +
  labs(x="% start treatment", y="% return for 2nd test", 
      fill="cost effectiveness plane") +
  theme_bw() + standard_theme
} )

# SAVE
if (F) {
  ggsave("output/full_CEA/increm_ICER_plane_vs_QFT.png", width=38,height=22,units="cm")
}
