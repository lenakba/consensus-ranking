library(tidyverse)
library(Rankcluster)

#------------------------- very simple simulation
set.seed(1234)
sim_oneset = simulISR(25, 0.9, 1:4)

d_sim_oneset = sim_oneset %>% as_tibble(.name_repair = "unique") %>% 
  mutate(resp_id = row_number()) %>%
  pivot_longer(1:4, values_to = "which_choice", names_to = "rank") %>% 
  mutate(rank = case_when(rank == "...1" ~ "b",
                          rank == "...4" ~ "w",
                          rank == "...3" ~ "m",
                          rank == "...2" ~ "m"))

#---- points (Step 1: per-participant point rate, Step 2: average across participants)
d_sim_oneset_points = d_sim_oneset %>% mutate(points = case_when(rank == "b" ~ 2,
                                                                 rank == "w" ~ 0,
                                                                 TRUE ~ 1)
                                              )

d_sim_oneset_sums = d_sim_oneset_points %>% 
  group_by(resp_id, which_choice) %>% 
  summarise(person_point_rate = sum(points) / n(), .groups = "drop") %>% 
  group_by(which_choice) %>% 
  summarise(points_rate = mean(person_point_rate)) %>% 
  ungroup()

d_sim_oneset_sums = d_sim_oneset_sums %>% 
  arrange(points_rate) %>% 
  mutate(intervention_fct = fct_inorder(as.character(which_choice)))

ggplot(d_sim_oneset_sums, aes(y = intervention_fct, x = points_rate)) +
  geom_bar(stat = "identity") +
  xlab("Points Rate") +
  ylab("Intervention") +
  lmisc::theme_uio(18)

#---------- best worst

d_sim_oneset_bw = d_sim_oneset %>% 
  mutate(rank_b = ifelse(rank == "b", 1, 0),
         rank_w = ifelse(rank == "w", 1, 0)
  )

d_sim_oneset_calc = d_sim_oneset_bw %>% 
  group_by(which_choice) %>% 
  summarise(n_best = sum(rank_b), n_worst = sum(rank_w)) %>% 
  ungroup()


d_sim_oneset_calc = d_sim_oneset_calc %>% 
  mutate(bw_score = n_best-n_worst,
         bw_ratio = n_best/n_worst,
         bw_sqr = sqrt(bw_ratio)) 

d_sim_oneset_calc = d_sim_oneset_calc %>% 
  arrange(bw_sqr) %>% 
  mutate(intervention_fct = fct_inorder(as.character(which_choice)))
ggplot(d_sim_oneset_calc, 
       aes(y = intervention_fct, x = bw_sqr)) +
  geom_bar(stat = "identity") +
  xlab("Best-Worse Ratio") +
  ylab("Intervention") +
  lmisc::theme_uio(18)

# ranks
rank_points = d_sim_oneset_sums %>% arrange(desc(points_rate)) %>% pull(which_choice)
rank_bw_score = d_sim_oneset_calc %>% arrange(desc(bw_score)) %>% pull(which_choice)
rank_bw_ratio = d_sim_oneset_calc %>% arrange(desc(bw_ratio)) %>% pull(which_choice)
rank_bw_sqr = d_sim_oneset_calc %>% arrange(desc(bw_sqr)) %>% pull(which_choice)

true_rank = 1:4
n_items = length(true_rank)
rank_same_points = which(rank_points == true_rank)
rank_same_bw_score = which(rank_bw_score == true_rank)
rank_same_bw_ratio = which(rank_bw_ratio == true_rank)
rank_same_bw_sqr = which(rank_bw_sqr == true_rank)

prop_correct_points = length(rank_same_points)/n_items
prop_correct_bw_score = length(rank_same_bw_score)/n_items
prop_correct_bw_ratio = length(rank_same_bw_ratio)/n_items
prop_correct_sqr = length(rank_same_bw_sqr)/n_items

#------------------------------- expand to many iterations

l_onesets = list()
n_sims = 1000
set.seed(1234)
for(i in 1:n_sims){
  
  sim_oneset = simulISR(25, 0.9, 1:4)
  
  d_sim_oneset = sim_oneset %>% as_tibble(.name_repair = "unique") %>% 
    mutate(resp_id = row_number()) %>%
    pivot_longer(1:4, values_to = "which_choice", names_to = "rank") %>% 
    mutate(rank = case_when(rank == "...1" ~ "b",
                            rank == "...4" ~ "w",
                            rank == "...3" ~ "m",
                            rank == "...2" ~ "m"))
  
  d_sim_oneset = d_sim_oneset %>% mutate(
    points = case_when(rank == "b" ~ 2, rank == "w" ~ 0, TRUE ~ 1),
    rank_b = ifelse(rank == "b", 1, 0),
    rank_w = ifelse(rank == "w", 1, 0)
  )
  
  
  l_onesets[[i]] = d_sim_oneset
  
}
  
# calc points (Step 1: per participant, Step 2: average across participants) and BWs
l_points = l_onesets %>% map(. %>%
                               group_by(resp_id, which_choice) %>%
                               summarise(person_point_rate = sum(points) / n(), .groups = "drop") %>%
                               group_by(which_choice) %>%
                               summarise(points_rate = mean(person_point_rate)) %>%
                               ungroup())
l_bw = l_onesets %>% map(. %>% 
                               group_by(which_choice) %>% 
                               summarise(n_best = sum(rank_b), n_worst = sum(rank_w)) %>% 
                               ungroup())
l_bw = l_bw %>% map(. %>% 
                      mutate(bw_score = n_best-n_worst,
                             bw_ratio = n_best/n_worst,
                             bw_sqr = sqrt(bw_ratio)) 
                    )

# calc proportion correct
# ranks
l_rank_points = l_points %>% map(. %>% arrange(desc(points_rate)) %>% pull(which_choice))
l_rank_bw_score = l_bw %>% map(. %>% arrange(desc(bw_score)) %>% pull(which_choice))
l_rank_bw_ratio = l_bw %>% map(. %>% arrange(desc(bw_ratio)) %>% pull(which_choice))
l_rank_bw_sqr = l_bw %>% map(. %>% arrange(desc(bw_sqr)) %>% pull(which_choice))

true_rank = 1:4
n_items = length(true_rank)
l_rank_same_points = l_rank_points %>% map(~which(. == true_rank))
l_rank_same_bw_score = l_rank_bw_score %>% map(~which(. == true_rank))
l_rank_same_bw_ratio = l_rank_bw_ratio %>% map(~which(. == true_rank))
l_rank_same_bw_sqr = l_rank_bw_sqr %>% map(~which(. == true_rank))

l_prop_correct_points = l_rank_same_points %>% map(~length(.)/n_items)
l_prop_correct_bw_score = l_rank_same_bw_score %>% map(~length(.)/n_items)
l_prop_correct_bw_ratio = l_rank_same_bw_ratio %>% map(~length(.)/n_items)
l_prop_correct_sqr = l_rank_same_bw_sqr %>% map(~length(.)/n_items)

prop_correct_points = unlist(l_prop_correct_points)
prop_correct_bw_score = unlist(l_prop_correct_bw_score)
prop_correct_bw_ratio = unlist(l_prop_correct_bw_ratio)
prop_correct_bw_sqr = unlist(l_prop_correct_sqr)

prop_correct_total_points = (sum(prop_correct_points == 1.0)/n_sims)*100
prop_correct_total_bw_score = (sum(prop_correct_bw_score == 1.0)/n_sims)*100
prop_correct_total_bw_ratio = (sum(prop_correct_bw_ratio == 1.0)/n_sims)*100
prop_correct_total_bw_sqr = (sum(prop_correct_bw_sqr == 1.0)/n_sims)*100
