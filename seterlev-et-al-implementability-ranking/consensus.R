library(tidyverse)
library(readxl)
library(lmisc) # local package for figure themes
library(flextable) # write table outputs
library(ggrepel)
library(ggpubr)
library(patchwork)

file_devs = "Developers_bws1.xlsx"
file_imps = "Implementers_bws1.xlsx"
file_devs2 = "Developers_bws2.xlsx"
file_imps2 = "Implementers_bws2.xlsx"
folder = "C:/Users/lenakba/OneDrive - Universitetet i Oslo/science projects/Per Vandvik/Consensus ranking project/R work/"

adress_devs = paste0(folder, file_devs)
adress_imps = paste0(folder, file_imps)
adress_devs2 = paste0(folder, file_devs2)
adress_imps2 = paste0(folder, file_imps2)

d_devs = read_excel(adress_devs)
d_imps = read_excel(adress_imps)
d_devs2 = read_excel(adress_devs2)
d_imps2 = read_excel(adress_imps2)

select_needed = function(d){d %>% select(sys_RespNum, starts_with("MaxDiff"))}
d_devs = select_needed(d_devs)
d_imps = select_needed(d_imps)
d_devs2 = select_needed(d_devs2)
d_imps2 = select_needed(d_imps2)

calc_n_sets = function(d){d %>% select(-sys_RespNum) %>% names(.) %>% length(.)/4}
n_sets_devs = calc_n_sets(d_devs)
n_sets_imps = calc_n_sets(d_imps) 
n_sets_devs2 = calc_n_sets(d_devs2)
n_sets_imps2 = calc_n_sets(d_imps2) 

longify_once = function(d, prefix){
  d_longified = d %>% 
    select(sys_RespNum, starts_with(prefix)) %>% 
    pivot_longer(2:5, 
                 values_to = prefix, 
                 names_to = "rank") %>% 
    mutate(rank = str_replace(rank, prefix, ""))
  d_longified
}

seq_sets_devs = 1:n_sets_devs
prefixes_devs = paste0("MaxDiffresourceintensive_", seq_sets_devs, "_")
l_devs_once = list()
for(i in 1:length(prefixes_devs)){
  l_devs_once[[i]] = longify_once(d_devs, prefixes_devs[i])
}

seq_sets_devs2 = 1:n_sets_devs2
prefixes_devs2 = paste0("MaxDiffresourceintensive_", seq_sets_devs2, "_")
l_devs_once2 = list()
for(i in 1:length(prefixes_devs2)){
  l_devs_once2[[i]] = longify_once(d_devs2, prefixes_devs2[i])
}

seq_sets_imps = 1:n_sets_imps
l_imps_once = list()
prefixes_imps = paste0("MaxDiffImplementers_", seq_sets_imps, "_")
for(i in 1:length(prefixes_imps)){
  l_imps_once[[i]] = longify_once(d_imps, prefixes_imps[i])
}

seq_sets_imps2 = 1:n_sets_imps2
l_imps_once2 = list()
prefixes_imps2 = paste0("MaxDiffImplementers_", seq_sets_imps2, "_")
for(i in 1:length(prefixes_imps2)){
  l_imps_once2[[i]] = longify_once(d_imps2, prefixes_imps2[i])
}

d_temp_devs = purrr::reduce(l_devs_once, left_join, by = c("sys_RespNum", "rank"))
d_temp_imps = purrr::reduce(l_imps_once, left_join, by = c("sys_RespNum", "rank"))
d_temp_devs2 = purrr::reduce(l_devs_once2, left_join, by = c("sys_RespNum", "rank"))
d_temp_imps2 = purrr::reduce(l_imps_once2, left_join, by = c("sys_RespNum", "rank"))

pivot_choices = function(d, prefixes) {
  d %>% pivot_longer(all_of(prefixes),
                     values_to = "which_choice",
                     names_to = "set")
}

d_dev_points = pivot_choices(d_temp_devs, prefixes_devs)
d_imp_points = pivot_choices(d_temp_imps, prefixes_imps)
d_dev_points2 = pivot_choices(d_temp_devs2, prefixes_devs2)
d_imp_points2 = pivot_choices(d_temp_imps2, prefixes_imps2)

ready_for_points_calc = function(d_longified){
  
  d_longified = d_longified %>% mutate(points = case_when(rank == "b" ~ 2, rank == "w" ~ 0, TRUE ~ 1))
  n_possible_responses = d_longified %>% 
    group_by(sys_RespNum) %>% 
    summarise(n_responses = n()) %>% 
    ungroup() %>% 
    summarise(most_responses = max(n_responses)) %>% 
    pull(most_responses)
  
  peeps_with_na = d_longified %>% 
    filter(is.na(which_choice)) %>% 
    group_by(sys_RespNum) %>% 
    count(which_choice) %>% 
    mutate(prop_mis_responses = n/n_possible_responses) %>% 
    filter(prop_mis_responses > 0.5) %>% 
    distinct(sys_RespNum) %>% pull()
  
  d_nomissing = d_longified %>% 
    filter(!sys_RespNum %in% peeps_with_na) %>% 
    filter(!is.na(which_choice))
  d_nomissing
}

d_dev_points_readied = ready_for_points_calc(d_dev_points)
d_imp_points_readied = ready_for_points_calc(d_imp_points)
d_dev_points_readied2 = ready_for_points_calc(d_dev_points2)
d_imp_points_readied2 = ready_for_points_calc(d_imp_points2)

calc_points = function(d_readied_points_calc){
  
  # Calculate point score and point rate per participant for each strategy
  # This ensures every participant has equal weight even when presentation counts vary across people
  d_person_rates = d_readied_points_calc %>% 
    filter(!is.na(which_choice)) %>% 
    group_by(sys_RespNum, which_choice) %>% 
    summarise(
      sum_points = sum(points),
      n_person_shown = n(),
      person_point_rate = sum_points / n_person_shown,
      .groups = "drop"
    )
  
  # Aggregate participant-level point rates across the group (mean & between-participant SD)
  d_final_sums_adjusted = d_person_rates %>% 
    group_by(which_choice) %>% 
    summarise(
      n_participants = n(),
      point_sum = sum(sum_points),
      n_shown = sum(n_person_shown),
      points_rate = mean(person_point_rate, na.rm = TRUE),
      point_sd_adj = sd(person_point_rate, na.rm = TRUE),
      points_rate_pooled = point_sum / n_shown,
      .groups = "drop"
    )
  
  d_final_sums_adjusted
}

d_devs_points_final = calc_points(d_dev_points_readied)
d_imps_points_final = calc_points(d_imp_points_readied)
d_devs_points_final2 = calc_points(d_dev_points_readied2)
d_imps_points_final2 = calc_points(d_imp_points_readied2)

# add labels
d_labels = read_excel("labels.xlsx") %>% select(which_choice, label)
d_devs_points_final = d_devs_points_final %>% left_join(d_labels, by ="which_choice")
d_imps_points_final = d_imps_points_final %>% left_join(d_labels, by ="which_choice")
d_devs_points_final2 = d_devs_points_final2 %>% left_join(d_labels, by ="which_choice")
d_imps_points_final2 = d_imps_points_final2 %>% left_join(d_labels, by ="which_choice")

# order by point rate first, then add intervention factor labels
d_devs_points_final = d_devs_points_final %>% 
  arrange(points_rate) %>% 
  mutate(label_fct = fct_inorder(label),
         intervention_fct = fct_inorder(as.character(which_choice))
  )

d_devs_points_final2 = d_devs_points_final2 %>% 
  arrange(points_rate) %>% 
  mutate(label_fct = fct_inorder(label),
         intervention_fct = fct_inorder(as.character(which_choice))
  )

d_imps_points_final = d_imps_points_final %>% 
  arrange(points_rate) %>% 
  mutate(label_fct = fct_inorder(label),
         intervention_fct = fct_inorder(as.character(which_choice))
  )

d_imps_points_final2 = d_imps_points_final2 %>% 
  arrange(points_rate) %>% 
  mutate(label_fct = fct_inorder(label),
         intervention_fct = fct_inorder(as.character(which_choice))
  )

#------------------------------ make figures

# Compute safe upper x-axis limits so +1 SD error bars are never dropped by ggplot2 scale limits
xmax_devs = max(2.0, ceiling(max(c(
  d_devs_points_final$points_rate + d_devs_points_final$point_sd_adj,
  d_devs_points_final2$points_rate + d_devs_points_final2$point_sd_adj
), na.rm = TRUE) * 10) / 10)

xmax_imps = max(1.8, ceiling(max(c(
  d_imps_points_final$points_rate + d_imps_points_final$point_sd_adj,
  d_imps_points_final2$points_rate + d_imps_points_final2$point_sd_adj
), na.rm = TRUE) * 10) / 10)

# developers
# round 1
plot_devs_round1 = ggplot(d_devs_points_final, aes(y = label_fct, x = points_rate)) +
  geom_bar(stat = "identity") +
  xlab("Mean participant point rate") +
  ylab(NULL) +
  geom_errorbarh(aes(y = label_fct, xmin = points_rate, xmax = points_rate + point_sd_adj)) +
  scale_x_continuous(limits = c(0, xmax_devs), breaks = scales::breaks_width(0.5, 0), expand = lmisc::expand_bar, oob = scales::oob_keep) + # warning! local R package theme
  lmisc::theme_uio(14) # warning! local R package theme

png("Developers round 1.png", res = 900, width=8, height = 6, units = "in")
plot_devs_round1
dev.off()

# round 2
plot_devs_round2 = ggplot(d_devs_points_final2, aes(y = label_fct, x = points_rate)) +
  geom_bar(stat = "identity") +
  xlab("Mean participant point rate") +
  ylab(NULL) +
  geom_errorbarh(aes(y = label_fct, xmin = points_rate, xmax = points_rate + point_sd_adj)) +
  scale_x_continuous(limits = c(0, xmax_devs), breaks = scales::breaks_width(0.5, 0), expand = lmisc::expand_bar, oob = scales::oob_keep) + # warning! local R package theme
  lmisc::theme_uio(14) # warning! local R package theme

png("Developers round 2.png", res = 900, width=8, height = 6, units = "in")
plot_devs_round2
dev.off()

#---------- assessment of change ---------

d_devs1_2 = d_devs_points_final %>% left_join(d_devs_points_final2 %>% 
                                     select(which_choice, points_rate2 = points_rate), 
                                   by = "which_choice")

d_devs1_2 = d_devs1_2 %>% mutate(point_diff = points_rate2 - points_rate)

plot_dev_diff = ggplot(d_devs1_2, aes(y = intervention_fct, x = point_diff)) +
  geom_vline(xintercept = 0, alpha = 0.3, linewidth = 3) + 
  geom_point(size = 3) +
  ylab(NULL) +
  xlab("Difference in point rate from round 1 to round 2") +
  lmisc::theme_line(18) # warning! local R package theme

png("Developers round 1 vs. 2 diff.png", res = 900, width=10, height = 8, units = "in")
plot_dev_diff
dev.off()

d_devs1_2 = d_devs1_2 %>% mutate(mean_points_rate = (points_rate + points_rate2)/2)

# Quasi-bland altman
grand_mean_rate = mean(d_devs1_2$mean_points_rate)
ba_lim_devs = max(0.35, ceiling(max(abs(d_devs1_2$point_diff), na.rm = TRUE) * 20) / 20)

plot_devs_quasi_blandaltman = ggplot(d_devs1_2, aes(y = mean_points_rate, x = point_diff)) +
  geom_vline(xintercept = 0, size = 1, alpha = 0.3) +
  geom_hline(yintercept = grand_mean_rate, size = 1, alpha = 0.3) +
  geom_point(size = 2) +
  ylab("Mean of round 1 and 2 point rates") +
  xlab("Difference between round 1 and round 2 point rates") +
  scale_x_continuous(limits = c(-ba_lim_devs, ba_lim_devs), breaks = scales::breaks_width(0.1, 0)) +
  lmisc::theme_uio(14) +
  geom_text(aes(label=as.character(which_choice)), 
            size=4,
            hjust = 0, nudge_y = 0.02) 

png("Developers round 1 vs. 2 blandaltman.png", res = 900, width=10, height = 6, units = "in")
plot_devs_quasi_blandaltman
dev.off()

d_devs_change_long = d_devs1_2 %>% 
  select(which_choice, points_rate, points_rate2) %>% 
  pivot_longer(2:3, names_to = "Round", values_to = "points_rate") %>% 
  mutate(Round = str_replace_all(Round, "points_rate2", "BWS 2"),
         Round = str_replace_all(Round, "points_rate", "BWS 1")
  )


expand_spaghetti = c(0, 0.05, 0.05, 0)
plot_devs_spaghetti = 
  ggplot(d_devs_change_long,
         aes(x = Round, y = points_rate, group = which_choice)) +
  geom_point(size = 1) +
  geom_line(linewidth = 0.5) +
  theme_line(14) +
  xlab(NULL) +
  ylab("Points rate") +
  geom_text_repel(
    aes(label = as.character(which_choice)),
    segment.color = "black",
    box.padding = unit(0.4, "lines")
  ) +
  scale_x_discrete(expand = expand_spaghetti)

png("Developers round 1 vs. 2.png", res = 900, width=10, height = 6, units = "in")
plot_devs_spaghetti
dev.off()



#------------------------------ final bigly plot

# developers
# round 1
plot_devs_round1 = ggplot(d_devs_points_final, aes(y = label_fct, x = points_rate)) +
  geom_bar(stat = "identity") +
  xlab(NULL) +
  ylab(NULL) +
  ggtitle("BWS1") +
  geom_errorbarh(aes(y = label_fct, xmin = points_rate, xmax = points_rate + point_sd_adj)) +
  scale_x_continuous(limits = c(0, xmax_devs), breaks = scales::breaks_width(0.5, 0), expand = lmisc::expand_bar, oob = scales::oob_keep) + # warning! local R package theme
  lmisc::theme_uio(14) # warning! local R package theme

# round 2
plot_devs_round2 = ggplot(d_devs_points_final2, aes(y = label_fct, x = points_rate)) +
  geom_bar(stat = "identity") +
  xlab("Point rate") +
  ylab(NULL) +
  ggtitle("BWS2") +
  geom_errorbarh(aes(y = label_fct, xmin = points_rate, xmax = points_rate + point_sd_adj)) +
  scale_x_continuous(limits = c(0, xmax_devs), breaks = scales::breaks_width(0.5, 0), expand = lmisc::expand_bar, oob = scales::oob_keep) + # warning! local R package theme
  lmisc::theme_uio(14) # warning! local R package theme

# no y axis label
expand_spaghetti = c(0, 0.05, 0.05, 0)
plot_devs_spaghetti = 
  ggplot(d_devs_change_long,
         aes(x = Round, y = points_rate, group = which_choice)) +
  geom_point(size = 1) +
  geom_line(linewidth = 0.5) +
  theme_line(14) +
  xlab(NULL) +
  ylab(NULL) +
  geom_text_repel(
    aes(label = as.character(which_choice)),
    segment.color = "black",
    box.padding = unit(0.4, "lines")
  ) +
  scale_x_discrete(expand = expand_spaghetti) +
  scale_y_continuous(limits = c(0, 2))

png("Developers BWS1 BWS2 Change.png", res = 900, width=15, height = 8, units = "in")
ggarrange(ggarrange(plot_devs_round1, plot_devs_round2, ncol = 1, labels = c("A", "B")), ggarrange(plot_devs_spaghetti, labels = "C"))   
dev.off()

#---------------------------------- implementers --------------------------------

plot_imps_round1 = ggplot(d_imps_points_final, aes(y = label_fct, x = points_rate)) +
  geom_bar(stat = "identity") +
  xlab("Mean participant point rate") +
  ylab(NULL) +
  geom_errorbarh(aes(y = label_fct, xmin = points_rate, xmax = points_rate + point_sd_adj)) +
  scale_x_continuous(limits = c(0, xmax_imps), breaks = scales::breaks_width(0.5, 0), expand = lmisc::expand_bar, oob = scales::oob_keep) + # warning! local R package theme
  theme_uio(14) # warning! local R package theme

png("Implementers round 1.png", res = 900, width=8, height = 6, units = "in")
plot_imps_round1
dev.off()

#--------- round 2
plot_imps_round2 = ggplot(d_imps_points_final2, aes(y = label_fct, x = points_rate)) +
  geom_bar(stat = "identity") +
  xlab("Mean participant point rate") +
  ylab(NULL) +
  geom_errorbarh(aes(y = label_fct, xmin = points_rate, xmax = points_rate + point_sd_adj)) +
  scale_x_continuous(limits = c(0, xmax_imps), breaks = scales::breaks_width(0.5, 0), expand = lmisc::expand_bar, oob = scales::oob_keep) + # warning! local R package theme
  lmisc::theme_uio(14) # warning! local R package theme

png("Implementers round 2.png", res = 900, width=8, height = 6, units = "in")
plot_imps_round2
dev.off()

#---------- assessment of change ---------

d_imps1_2 = d_imps_points_final %>% left_join(d_imps_points_final2 %>% 
                                                select(which_choice, points_rate2 = points_rate), 
                                              by = "which_choice")

d_imps1_2 = d_imps1_2 %>% mutate(point_diff = points_rate2 - points_rate)

plot_imp_diff = ggplot(d_imps1_2, aes(y = intervention_fct, x = point_diff)) +
  geom_vline(xintercept = 0, alpha = 0.3, linewidth = 3) + 
  geom_point(size = 3) +
  ylab(NULL) +
  xlab("Difference in point rate from round 1 to round 2") +
  scale_x_continuous(breaks = scales::breaks_width(0.05, 0)) +
  lmisc::theme_line(18) # warning! local R package theme 

png("Implementers round 1 vs. 2 diff.png", res = 900, width=10, height = 8, units = "in")
plot_imp_diff
dev.off()

# Quasi-bland altman
d_imps1_2 = d_imps1_2 %>% mutate(mean_points_rate = (points_rate + points_rate2)/2)
grand_mean_rate = mean(d_imps1_2$mean_points_rate)
ba_lim_imps = max(0.35, ceiling(max(abs(d_imps1_2$point_diff), na.rm = TRUE) * 20) / 20)

plot_imps_quasi_blandaltman = ggplot(d_imps1_2, aes(y = mean_points_rate, x = point_diff)) +
  geom_vline(xintercept = 0, size = 1, alpha = 0.3) +
  geom_hline(yintercept = grand_mean_rate, size = 1, alpha = 0.3) +
  geom_point(size = 2) +
  ylab("Mean of round 1 and 2 point rates") +
  xlab("Difference between round 1 and round 2 point rates") +
  scale_x_continuous(limits = c(-ba_lim_imps, ba_lim_imps), breaks = scales::breaks_width(0.1, 0)) +
  lmisc::theme_uio(14) +
  geom_text(aes(label=as.character(which_choice)), 
            size=4,
            hjust = 0, nudge_y = 0.02) 

png("Implementers round 1 vs. 2 blandaltman.png", res = 900, width=10, height = 6, units = "in")
plot_imps_quasi_blandaltman
dev.off()

d_imps_change_long = d_imps1_2 %>% 
  select(which_choice, points_rate, points_rate2) %>% 
  pivot_longer(2:3, names_to = "Round", values_to = "points_rate") %>% 
  mutate(Round = str_replace_all(Round, "points_rate2", "BWS 2"),
         Round = str_replace_all(Round, "points_rate", "BWS 1")
         )

plot_imps_spaghetti = ggplot(d_imps_change_long,
       aes(x = Round, y = points_rate, group = which_choice)) +
  geom_point(size = 1) +
  geom_line(linewidth = 0.5) +
  theme_line(14) +
  xlab(NULL) +
  ylab("Points rate") +
  geom_text_repel(
    aes(label = as.character(which_choice)),
    segment.color = "black",
    box.padding = unit(0.4, "lines")
  ) + 
  scale_x_discrete(expand = expand_spaghetti)

png("Implementers round 1 vs. 2.png", res = 900, width=10, height = 6, units = "in")
plot_imps_spaghetti
dev.off()


#-------------- Final bigly plot

plot_imps_round1 = ggplot(d_imps_points_final, aes(y = label_fct, x = points_rate)) +
  geom_bar(stat = "identity") +
  xlab(NULL) +
  ylab(NULL) +
  ggtitle("BWS1") +
  geom_errorbarh(aes(y = label_fct, xmin = points_rate, xmax = points_rate + point_sd_adj)) +
  scale_x_continuous(limits = c(0, xmax_imps), breaks = scales::breaks_width(0.5, 0), expand = lmisc::expand_bar, oob = scales::oob_keep) + # warning! local R package theme
  theme_uio(14) # warning! local R package theme

plot_imps_round2 = ggplot(d_imps_points_final2, aes(y = label_fct, x = points_rate)) +
  geom_bar(stat = "identity") +
  xlab("Point rate") +
  ylab(NULL) +
  ggtitle("BWS2") +
  geom_errorbarh(aes(y = label_fct, xmin = points_rate, xmax = points_rate + point_sd_adj)) +
  scale_x_continuous(limits = c(0, xmax_imps), breaks = scales::breaks_width(0.5, 0), expand = lmisc::expand_bar, oob = scales::oob_keep) + # warning! local R package theme
  lmisc::theme_uio(14) # warning! local R package theme

ymax_imps_spag = max(1.5, ceiling(max(d_imps_change_long$points_rate, na.rm = TRUE) * 10) / 10)

plot_imps_spaghetti = ggplot(d_imps_change_long,
                             aes(x = Round, y = points_rate, group = which_choice)) +
  geom_point(size = 1) +
  geom_line(linewidth = 0.5) +
  theme_line(14) +
  xlab(NULL) +
  ylab(NULL) +
  geom_text_repel(
    aes(label = as.character(which_choice)),
    segment.color = "black",
    box.padding = unit(0.4, "lines")
  ) + 
  scale_x_discrete(expand = expand_spaghetti) +
  scale_y_continuous(limits = c(NA, ymax_imps_spag))

png("Implementers BWS1 BWS2 Change.png", res = 900, width=15, height = 8, units = "in")
ggarrange(ggarrange(plot_imps_round1, plot_imps_round2, ncol = 1, labels = c("A", "B")), ggarrange(plot_imps_spaghetti, labels = "C"))   
dev.off()



#----------------------------- tables ---------------------------

# data for table

order_for_table = function(d_point_res){
  d_tabled = d_point_res %>% 
    arrange(desc(points_rate)) %>% 
    transmute(
      Strategy = label_fct,
      `Point score` = point_sum,
      `n presentations` = n_shown,
      `Point rate` = round(points_rate, 2),
      `Point rate SD` = round(point_sd_adj, 2)
    )
  d_tabled
}

# round 1
d_devs_first_round = order_for_table(d_devs_points_final)
d_imps_first_round = order_for_table(d_imps_points_final)

d_devs_first_round_table = flextable(d_devs_first_round)
d_imps_first_round_table = flextable(d_imps_first_round)

d_devs_first_round2 = order_for_table(d_devs_points_final2)
d_imps_first_round2 = order_for_table(d_imps_points_final2)

d_devs_first_round_table2 = flextable(d_devs_first_round2)
d_imps_first_round_table2 = flextable(d_imps_first_round2)

# Saving multiple tables with titles
save_as_docx(
  `Developers round 1` = d_devs_first_round_table,
  `Developers round 2` = d_devs_first_round_table2,
  `Implementers round 1` = d_imps_first_round_table,
  `Implementers round 2` = d_imps_first_round_table2,
  path = "consensus tables.docx"
)

# -------------------------- combining imps and devs

d_devs_for_join = d_devs_points_final %>% select(which_choice, devs_points_rate = points_rate)
d_imps_for_join = d_imps_points_final %>% select(which_choice, imps_points_rate = points_rate)

d_round1 = d_devs_for_join %>% full_join(d_imps_for_join, by = "which_choice")
cor.test(d_round1$devs_points_rate, d_round1$imps_points_rate, method = "spearman")

d_devs_for_join2 = d_devs_points_final2 %>% select(which_choice, devs_points_rate = points_rate)
d_imps_for_join2 = d_imps_points_final2 %>% select(which_choice, imps_points_rate = points_rate)

d_round2 = d_devs_for_join2 %>% full_join(d_imps_for_join2, by = "which_choice")
cor.test(d_round2$devs_points_rate, d_round2$imps_points_rate, method = "spearman")

xlim_dvi = c(
  min(0.2, floor(min(c(d_round1$devs_points_rate, d_round2$devs_points_rate), na.rm = TRUE) * 20) / 20),
  max(1.75, ceiling(max(c(d_round1$devs_points_rate, d_round2$devs_points_rate), na.rm = TRUE) * 20) / 20 + 0.05)
)
ylim_dvi = c(
  min(0.5, floor(min(c(d_round1$imps_points_rate, d_round2$imps_points_rate), na.rm = TRUE) * 20) / 20),
  max(1.5, ceiling(max(c(d_round1$imps_points_rate, d_round2$imps_points_rate), na.rm = TRUE) * 20) / 20 + 0.05)
)

# 
plot_devs_vs_imps_round1 = ggplot(d_round1, aes(y = imps_points_rate, x = devs_points_rate)) +
  geom_hline(yintercept = 1, alpha = 0.3) +
  geom_vline(xintercept = 1, alpha = 0.3) +
  geom_point(size = 2) +
  geom_text(aes(label=as.character(which_choice)), 
            size=4,
            hjust = 0, nudge_y = 0.02) + 
  xlab("Development Group Point Rate") +
  ylab("Implementation Group Point Rate") +
  scale_y_continuous(limits = ylim_dvi, breaks = scales::breaks_width(0.2, 0)) +
  scale_x_continuous(limits = xlim_dvi, breaks = scales::breaks_width(0.2, 0)) +
  theme_uio(14) +
  theme(
    panel.grid.major.x = element_line(color = "grey90", linewidth = 0.4),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.4),
    panel.grid.minor = element_blank()
  )

#----- round 2
plot_devs_vs_imps_round2 = ggplot(d_round2, aes(y = imps_points_rate, x = devs_points_rate)) +
  geom_hline(yintercept = 1, alpha = 0.3) +
  geom_vline(xintercept = 1, alpha = 0.3) +
  geom_point(size = 2) +
  geom_text(aes(label=as.character(which_choice)), 
            size=4,
            hjust = 0, nudge_y = 0.02) + 
  xlab("Development Group Point Rate") +
  ylab("Implementation Group Point Rate") +
  scale_y_continuous(limits = ylim_dvi, breaks = scales::breaks_width(0.2, 0)) +
  scale_x_continuous(limits = xlim_dvi, breaks = scales::breaks_width(0.2, 0)) +
  theme_uio(14) +
  theme(
    panel.grid.major.x = element_line(color = "grey90", linewidth = 0.4),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.4),
    panel.grid.minor = element_blank()
  )

combined_plot = (plot_devs_vs_imps_round1 + plot_devs_vs_imps_round2) +
  plot_annotation(tag_levels = list(c("(A) BWS1", "(B) BWS2"))) &
  theme(plot.tag = element_text(size = 14, face = "bold"),
        plot.tag.position = c(0.2, 0.98))   # x, y as fractions of each panel

png("Implementers vs. developers combined with grid.png", res = 900, width = 16, height = 6, units = "in")
combined_plot
dev.off()

#-------------------------------------sensitivity test using best-worst approach -------------------------------------
calc_bw_sensitivity = function(d_readied, d_points_final){
  d_bw = d_readied %>% 
    filter(!is.na(which_choice)) %>% 
    mutate(
      rank_b = if_else(rank == "b", 1L, 0L),
      rank_w = if_else(rank == "w", 1L, 0L)
    ) %>% 
    group_by(which_choice) %>% 
    summarise(
      n_best = sum(rank_b),
      n_worst = sum(rank_w),
      n_shown = n(),
      .groups = "drop"
    ) %>% 
    mutate(
      bw_score = n_best - n_worst,
      bw_score_adj_nshown = bw_score / n_shown,
      bw_ratio_haldane = (n_best + 0.5) / (n_worst + 0.5),
      bw_sqr = sqrt(bw_ratio_haldane)
    ) %>% 
    left_join(
      d_points_final %>% select(which_choice, points_rate, points_rate_pooled),
      by = "which_choice"
    )
  d_bw
}

d_dev_bw_calc_adj = calc_bw_sensitivity(d_dev_points_readied, d_devs_points_final) %>% 
  arrange(bw_sqr) %>% 
  mutate(intervention_fct = fct_inorder(as.character(which_choice)))

# Rank correlation checks: person-averaged point rate vs. pooled/standardized BW score, raw BW count, and sqrt(B/W)
cor.test(d_dev_bw_calc_adj$points_rate, d_dev_bw_calc_adj$bw_score_adj_nshown, method = "spearman")
cor.test(d_dev_bw_calc_adj$points_rate, d_dev_bw_calc_adj$bw_score, method = "spearman")
cor.test(d_dev_bw_calc_adj$points_rate, d_dev_bw_calc_adj$bw_sqr, method = "spearman")

ggplot(d_dev_bw_calc_adj, 
       aes(y = intervention_fct, x = bw_sqr)) +
  geom_bar(stat = "identity") +
  xlab("Best-Worst Square-Root Ratio") +
  ylab("Intervention") +
  theme_uio(18)


#-------------------------------------sensitivity test: missing individuals score opposite -------------------------------------
# Keep all individuals (do not remove >50% missing respondents).
# Simulate missing individuals as scoring completely opposite to the main analysis ranking:
# 2 points for the lowest 7 strategies, 1 point for the middle 6 strategies, and 0 points for the top 6 strategies.
# Then run the exact same calc_points() function as the main analysis.

ready_with_opposite_missing = function(d_longified, d_main_points_final){
  
  d_scored = d_longified %>% 
    mutate(points = case_when(rank == "b" ~ 2, rank == "w" ~ 0, TRUE ~ 1))
  
  n_possible_responses = d_scored %>% 
    group_by(sys_RespNum) %>% 
    summarise(n_responses = n(), .groups = "drop") %>% 
    summarise(most_responses = max(n_responses)) %>% 
    pull(most_responses)
  
  peeps_with_na = d_scored %>% 
    filter(is.na(which_choice)) %>% 
    group_by(sys_RespNum) %>% 
    summarise(n = n(), .groups = "drop") %>% 
    mutate(prop_mis_responses = n / n_possible_responses) %>% 
    filter(prop_mis_responses > 0.5) %>% 
    pull(sys_RespNum)
  
  # Observed non-missing responses for retained individuals
  d_observed = d_scored %>% 
    filter(!sys_RespNum %in% peeps_with_na) %>% 
    filter(!is.na(which_choice)) %>% 
    select(sys_RespNum, which_choice, points)
  
  # Opposite scores based on main analysis ranking (ascending: lowest 7 -> 2, middle 6 -> 1, top 6 -> 0)
  d_opposite_scores = d_main_points_final %>% 
    arrange(points_rate) %>% 
    mutate(points = c(rep(2, 7), rep(1, 6), rep(0, 6))) %>% 
    select(which_choice, points)
  
  # Average presentations per strategy in a completed questionnaire
  n_pres_per_strategy = max(1L, as.integer(round(n_possible_responses / nrow(d_opposite_scores))))
  
  # Simulated opposite-score rows for missing individuals (returns 0 rows cleanly if none had >50% missing)
  d_sim_missing = tidyr::expand_grid(
    sys_RespNum = peeps_with_na,
    rep_idx = seq_len(n_pres_per_strategy),
    d_opposite_scores
  ) %>% 
    select(sys_RespNum, which_choice, points)
  
  bind_rows(d_observed, d_sim_missing)
}

run_missing_sensitivity = function(d_longified, d_main_points_final, d_labels){
  d_sens_ready = ready_with_opposite_missing(d_longified, d_main_points_final)
  d_sens_final = calc_points(d_sens_ready) %>% 
    left_join(d_labels, by = "which_choice") %>% 
    arrange(points_rate) %>% 
    mutate(
      label_fct = fct_inorder(label),
      intervention_fct = fct_inorder(as.character(which_choice))
    )
  d_sens_final
}

d_devs_missing_sens1 = run_missing_sensitivity(d_dev_points, d_devs_points_final, d_labels)
d_imps_missing_sens1 = run_missing_sensitivity(d_imp_points, d_imps_points_final, d_labels)

# Compare main vs. opposite-missing sensitivity rankings (Spearman rank correlation)
d_devs_sens_comp1 = d_devs_points_final %>% 
  left_join(d_devs_missing_sens1 %>% select(which_choice, points_rate_sens = points_rate, point_sd_sens = point_sd_adj), by = "which_choice")
d_imps_sens_comp1 = d_imps_points_final %>% 
  left_join(d_imps_missing_sens1 %>% select(which_choice, points_rate_sens = points_rate, point_sd_sens = point_sd_adj), by = "which_choice")

cor.test(d_devs_sens_comp1$points_rate, d_devs_sens_comp1$points_rate_sens, method = "spearman")
cor.test(d_imps_sens_comp1$points_rate, d_imps_sens_comp1$points_rate_sens, method = "spearman")

# Save sensitivity tables to Word using the exact same table formatter
save_as_docx(
  `Developers round 1 (opposite-missing sensitivity)` = flextable(order_for_table(d_devs_missing_sens1)),
  `Implementers round 1 (opposite-missing sensitivity)` = flextable(order_for_table(d_imps_missing_sens1)),
  path = "consensus tables missing sensitivity.docx"
)

# Optional overlay figures showing main bars + "|" tick marks for opposite-missing sensitivity point rates
plot_devs_round1_sens = ggplot(d_devs_sens_comp1, aes(y = label_fct, x = points_rate)) +
  geom_bar(stat = "identity") +
  xlab("Mean participant point rate") +
  ylab(NULL) +
  geom_point(aes(y = label_fct, x = points_rate_sens), shape = "|", size = 6) +
  scale_x_continuous(limits = c(0, xmax_devs), breaks = scales::breaks_width(0.5, 0), expand = lmisc::expand_bar, oob = scales::oob_keep) +
  lmisc::theme_uio(14)

png("Developers round 1 with sensitivity bars.png", res = 900, width = 8, height = 6, units = "in")
plot_devs_round1_sens
dev.off()

xmax_imps_sens = max(xmax_imps, ceiling(max(d_imps_sens_comp1$points_rate_sens, na.rm = TRUE) * 10) / 10)

plot_imps_round1_sens = ggplot(d_imps_sens_comp1, aes(y = label_fct, x = points_rate)) +
  geom_bar(stat = "identity") +
  xlab("Mean participant point rate") +
  ylab(NULL) +
  geom_point(aes(y = label_fct, x = points_rate_sens), shape = "|", size = 6) +
  scale_x_continuous(limits = c(0, xmax_imps_sens), breaks = scales::breaks_width(0.5, 0), expand = lmisc::expand_bar, oob = scales::oob_keep) +
  lmisc::theme_uio(14)

png("Implementers round 1 with sensitivity bars.png", res = 900, width = 8, height = 6, units = "in")
plot_imps_round1_sens
dev.off()