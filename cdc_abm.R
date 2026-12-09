options(scipen = 999)
library(dplyr)
library(purrr)
library(reshape)
library(tidyr)
library(readxl)
library(sf)
library(ggplot2)
library(ggrepel)

###########
setwd("C:/Users/LENOVO/Desktop/cdc_abm/nuovi_dati")
distretti_allineamento <- read_xlsx("distretti_allineamento.xlsx")

df_list <- list()

for (i in list.files("pop", pattern = "\\.csv$")) {
  
  df_list[[i]] <- read.csv(paste0("pop/", i), sep = ";")
  
  df_list[[i]]$distretto <- sub("\\.csv$", "", sub("^pop_", "", i))
}

df <- bind_rows(df_list)
df <- df %>% select(distretto, everything())
df <- df %>%
  dplyr::rename(
    classi_eta = Classi.età,
    italiane_f = Italiane.F,
    italiani_m = Italiani.M,
    straniere_f = Straniere.F,
    stranieri_m = Stranieri.M
  )

df <- df %>%
  mutate(
    classi_eta =
    case_when(
      classi_eta == "05-set" ~ "05-09",
      classi_eta == "ott-14" ~ "10-14",
      TRUE ~ classi_eta
    )
  )

df <- df %>%
  mutate(
    maschi = rowSums(across(c(italiani_m, stranieri_m)), na.rm = TRUE),
    femmine = rowSums(across(c(italiane_f, straniere_f)), na.rm = TRUE)
  )

df <- df %>%
  mutate(
    fascia_eta = case_when(
      classi_eta %in% c("0-4", "05-09" ,"10-14" ,"15-19") ~ "0_19",
      classi_eta %in% c("20-24",  "25-29" , "30-34" , "35-39") ~ "20_39",
      classi_eta %in% c("40-44",   "45-49",   "50-54",   "55-59" ) ~ "40_59",
      classi_eta %in% c("60-64", "65-69", "70-74", "75-79" ) ~ "60_79",
      classi_eta %in% c( "80-84", "85+"  ) ~ "80plus",
      TRUE ~ classi_eta
    )
  )


df_agg <- df %>%
  select(distretto, maschi, femmine, fascia_eta) %>%
  pivot_longer(
    cols = c(maschi, femmine),
    names_to = "genere",
    values_to = "count_genere"
  ) %>%
  group_by(distretto, fascia_eta, genere) %>%
  summarise(
    count_genere = sum(count_genere, na.rm = TRUE),
    .groups = "drop"
  )

writexl::write_xlsx(df_agg, "pop/demo_distretti.xlsx")

########### scocar #####

df_listscocar <- list()

for (i in list.files("scocar", pattern = "\\.csv$")) {
  
  df_listscocar[[i]] <- read.csv(paste0("scocar/", i), sep = ";")
  
  df_listscocar[[i]]$fascia_eta <- sub("\\.csv$", "", sub(".*_", "", i))
}

dfscocar <- bind_rows(df_listscocar)

dfscocar <- dfscocar %>%
  group_by(DISTRETTO, fascia_eta) %>%
  summarise(
    scocar_m = sum(scocar_m, na.rm = TRUE),
    scocar_f = sum(scocar_f, na.rm = TRUE),
    .groups = "drop"
  )

## diabete

df_listdiab <- list()

for (i in list.files("diabete", pattern = "\\.csv$")) {
  
  df_listdiab[[i]] <- read.csv(paste0("diabete/", i), sep = ";")
  
  df_listdiab[[i]]$fascia_eta <- sub("\\.csv$", "", sub(".*_", "", i))
}

dfdiab <- bind_rows(df_listdiab)

dfdiab <- dfdiab %>%
  group_by(DISTRETTO, fascia_eta) %>%
  summarise(
    diab_m = sum(diab_m, na.rm = TRUE),
    diab_f = sum(diab_f, na.rm = TRUE),
    .groups = "drop"
  )

dfscocar <- dfscocar %>%
  mutate(
    fascia_eta = case_when(
      fascia_eta == "0to19" ~ "0_19",
      fascia_eta == "20to39" ~ "20_39",
      fascia_eta == "40to59" ~ "40_59",
      fascia_eta == "60to79" ~ "60_79",
      TRUE ~ fascia_eta 
      
    )
  )

dfdiab <- dfdiab %>%
  mutate(
    fascia_eta = case_when(
      fascia_eta == "0to19" ~ "0_19",
      fascia_eta == "20to39" ~ "20_39",
      fascia_eta == "40to59" ~ "40_59",
      fascia_eta == "60to79" ~ "60_79",
      TRUE ~ fascia_eta 
      
    )
  )

df_agg <- df_agg %>% filter(fascia_eta != "0_19")
dfdiab <- dfdiab %>% filter(fascia_eta != "0_19") %>% dplyr::rename(distretto = DISTRETTO)
dfscocar <- dfscocar %>% filter(fascia_eta != "0_19") %>% dplyr::rename(distretto = DISTRETTO)

dfdiablong <- dfdiab %>%
  tidyr::pivot_longer(
    cols = c(diab_m, diab_f),
    names_to = "genere",
    values_to = "count_diab"
  ) %>%
  mutate(
    genere = case_when(
      genere == "diab_m" ~ "maschi",
      genere == "diab_f" ~ "femmine",
      TRUE ~ genere
    )
  ) %>%
  mutate(
    distretto = coalesce(
      distretti_allineamento$distretti_corretto[
        match(distretto, distretti_allineamento$distretti_malattie)
      ],
      distretto
    )
  )

dfscocarlong <- dfscocar %>%
  tidyr::pivot_longer(
    cols = c(scocar_m, scocar_f),
    names_to = "genere",
    values_to = "count_scocar"
  ) %>%
  mutate(
    genere = case_when(
      genere == "scocar_m" ~ "maschi",
      genere == "scocar_f" ~ "femmine",
      TRUE ~ genere
    )
  )  %>%
  mutate(
    distretto = coalesce(
      distretti_allineamento$distretti_corretto[
        match(distretto, distretti_allineamento$distretti_malattie)
      ],
      distretto
    )
  )

  

dft <- df_agg %>%
  left_join(dfscocarlong, by = c("distretto","fascia_eta","genere")) %>%
  left_join(dfdiablong, by = c("distretto","fascia_eta","genere")) 

dft <- dft %>%
  mutate(
    noscocar = count_genere - count_scocar,
    nodiab = count_genere - count_diab
  )

##

dft <- dft %>%
  mutate(
    genere = recode(
      genere,
      "maschi" = "male",
      "femmine" = "female"
    )
  ) %>%
  dplyr::rename(
    unit = distretto,
    gender = genere,
    age = fascia_eta
  )

m_gender <- dft %>%
  group_by(unit, gender) %>%
  summarise(
    value = sum(count_genere),
    .groups = "drop"
  )

m_age <- dft %>%
  group_by(unit, age) %>%
  summarise(
    value = sum(count_genere),
    .groups = "drop"
  )

m_diab <- dft %>%
  group_by(unit) %>%
  summarise(
    yes = sum(count_diab),
    no = sum(nodiab),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(yes, no),
    names_to = "diab",
    values_to = "value"
  )

m_hf <- dft %>%
  group_by(unit) %>%
  summarise(
    yes = sum(count_scocar),
    no = sum(noscocar),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(yes, no),
    names_to = "hf",
    values_to = "value"
  )

m_age_diab <- dft %>%
  group_by(unit, age) %>%
  summarise(
    yes = sum(count_diab),
    no = sum(nodiab),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(yes, no),
    names_to = "diab",
    values_to = "value"
  )

m_age_hf <- dft %>%
  group_by(unit, age) %>%
  summarise(
    yes = sum(count_scocar),
    no = sum(noscocar),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(yes, no),
    names_to = "hf",
    values_to = "value"
  )

m_gender_age_diab <- dft %>%
  group_by(unit, gender, age) %>%
  summarise(
    yes = sum(count_diab),
    no = sum(nodiab),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(yes, no),
    names_to = "diab",
    values_to = "value"
  )

m_gender_age_hf <- dft %>%
  group_by(unit, gender, age) %>%
  summarise(
    yes = sum(count_scocar),
    no = sum(noscocar),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(yes, no),
    names_to = "hf",
    values_to = "value"
  )

mod_input <- bind_rows(
  m_gender,
  m_age,
  m_diab,
  m_hf,
  m_age_diab,
  m_age_hf,
  m_gender_age_diab,
  m_gender_age_hf
) %>%
  select(unit, gender, age, diab, hf, value)

mod_input <- mod_input %>%
  mutate(
    constraint = case_when(
      !is.na(gender) ~ 1,
      !is.na(age) & is.na(diab) & is.na(hf) ~ 2,
      is.na(age) & !is.na(diab) ~ 3,
      is.na(age) & !is.na(hf) ~ 4,
      !is.na(age) & !is.na(diab) ~ 5,
      !is.na(age) & !is.na(hf) ~ 6
    )
  ) %>%
  arrange(
    unit,
    constraint,
    desc(gender),
    desc(diab),
    desc(hf),
    age
  ) %>%
  select(-constraint)

mod_input <- mod_input %>%
  mutate(age = gsub("_","",age))

write.table(
  mod_input,
  "input_tuple_diabhf3.csv",
  sep = ";",
  row.names = FALSE,
  quote = FALSE,
  na = ""
)

### shapefile

shp <- read_sf("C:/Users/LENOVO/Desktop/cdc_abm/data_gis/output_verificati/lazio_distretti.shp")
shp <- shp %>% dplyr::rename(distretto = Distretto)

shp <- shp %>% 
  mutate(
    distretto = coalesce(
      distretti_allineamento$distretti_corretto[
        match(distretto, distretti_allineamento$distretti_shapefile)
      ],
      distretto
    )
  )

write_sf(shp,"distretti_allineato.shp")
shp2 <- read_sf("distretti_allineato.shp")
shp2 %>% ggplot() + geom_sf() + theme_bw()

### cdc

cdc <- read_xlsx("C:/Users/LENOVO/Desktop/cdc_abm/nuovi_dati/distretti/CdC_Lazio_distretti.xlsx")
cdc <- cdc %>% mutate(
  nome_cdc =  stringr::str_to_lower(gsub(" ","_",nome_cdc))
)
writexl::write_xlsx(cdc, "C:/Users/LENOVO/Desktop/cdc_abm/nuovi_dati/distretti/CdC_Lazio_distretti_corr.xlsx")

########### results #############

setwd("C:/Users/LENOVO/Desktop/cdc_abm/results_correctedmax/")

# mod_no12 <- read.csv("results_no12.csv", sep = ",")
# mod_no12 <- mod_no12 %>% mutate(
#   cond_spec = "no_spec"
# ) %>%
#   select(cond_spec, everything())
# mod_min12 <- read.csv("results_min12.csv", sep = ",")
# mod_min12 <- mod_min12 %>% mutate(
#   cond_spec = "min_spec"
# ) %>%
#   select(cond_spec, everything())
# mod_max12 <- read.csv("results_max12.csv", sep = ",")
# mod_max12 <- mod_max12 %>% mutate(
#   cond_spec = "max_spec"
# ) %>%
#   select(cond_spec, everything())
# 
# mod_regional <- rbind(mod_no12,mod_min12,mod_max12)
# mod_regional <- mod_regional %>%
#   group_by(cond_spec) %>%
#   mutate(step = row_number() - 1) %>%
#   ungroup() %>%
#   select(step, everything())
# write.csv(mod_regional,file="mod_regional.csv")
# 
# #
# 
# results_district_no12 <- read.csv("results_district_no12.csv", sep = ",")
# results_district_no12 <- results_district_no12 %>% mutate(
#   cond_spec = "no_spec"
# ) %>%
#   select(cond_spec, everything())
# results_district_min12 <- read.csv("results_district_min12.csv", sep = ",")
# results_district_min12 <- results_district_min12 %>% mutate(
#   cond_spec = "min_spec"
# ) %>%
#   select(cond_spec, everything())
# results_district_max12 <- read.csv("results_district_max12.csv", sep = ",")
# results_district_max12 <- results_district_max12 %>% mutate(
#   cond_spec = "max_spec"
# ) %>%
#   select(cond_spec, everything())
# 
# mod_district <- rbind(results_district_no12,results_district_min12,results_district_max12)
# write.csv(mod_district,file="mod_district.csv")
# # 
# # #
# # 
# results_conditions_no12long <- read.csv("results_conditions_no12long.csv", sep = ",")
# results_conditions_no12long <- results_conditions_no12long %>% mutate(
#   cond_spec = "no_spec"
# ) %>%
#   select(cond_spec, everything())
# results_conditions_min12long <- read.csv("results_conditions_min12long.csv", sep = ",")
# results_conditions_min12long <- results_conditions_min12long %>% mutate(
#   cond_spec = "min_spec"
# ) %>%
#   select(cond_spec, everything())
# results_conditions_max12long <- read.csv("results_conditions_max12long.csv", sep = ",")
# results_conditions_max12long <- results_conditions_max12long %>% mutate(
#   cond_spec = "max_spec"
# ) %>%
#   select(cond_spec, everything())
# 
# mod_conditions <- rbind(results_conditions_no12long,results_conditions_min12long,results_conditions_max12long)
# write.csv(mod_conditions,file="mod_conditions.csv")

mod_regional <- read.csv("mod_regional.csv", row.names = 1) 
mod_district <- read.csv("mod_district.csv", row.names = 1)
mod_conditions <- read.csv("mod_conditions.csv", row.names = 1)

# cumulative discharged and workload

# ggplot(mod_regional, aes(x = step, y = (cumulative_discharged), color = cond_spec)) + 
#   geom_point() +
#   scale_y_continuous(labels = scales::label_number(
#     big.mark = ".",
#     decimal.mark = ","
#   )) +
#   theme_bw()
#   
# mod_regional <- mod_regional %>%
#   group_by(cond_spec) %>%
#   arrange(step, .by_group = TRUE) %>%
#   mutate(cumulative_unsatisfied = cumsum(unsatisfied)) %>%
#   ungroup()
# 
# ggplot(mod_regional, aes(x = step, 
#                          y = cumulative_unsatisfied, 
#                          color = cond_spec)) +
#   geom_line() +
#   scale_y_continuous(labels = scales::label_number()) +
#   labs(
#     x = "Simulation hour",
#     y = "Cumulative unsatisfied requests",
#     color = "Specialization"
#   ) +
#   theme_bw()
# 
# 
#  mod_regional <- mod_regional %>%
#  mutate(
#             total_capacity = available_spots + remaining,
#              utilization_rate = assisted / total_capacity
#          )
#  ggplot(mod_regional, aes(x = step, 
#                                  y = utilization_rate, 
#                               color = cond_spec)) + 
#       geom_line() +
#       scale_y_continuous(labels = scales::label_percent()) +
#        labs(
#              x = "Simulation step",
#              y = "Capacity utilization rate",
#              color = "Specialization"
#          ) +
#    theme_bw()
#  
# 
# 
# # district
# # pct cumulative discharged
# 
#  
# mod_district %>% filter(distretto == "Roma_4_3") %>% 
#   ggplot(aes(x = Step, y = , color = cond_spec)) +
#   geom_line() +
#   theme_bw()
# 
# 
# # condition
# 
# mod_conditions %>% filter(distretto == "Roma_2_7") %>%
#   ggplot(aes(x = Step, y = pct_cumulative_discharged, color = cond_spec)) +
#   geom_line() +
#   facet_wrap(~ condition) +
#   theme_bw()
# 
# ############
# 
# mod_conditions_regional <- mod_conditions %>%
#   group_by(cond_spec, Step, condition) %>%
#   summarise(
#     n_eligible = sum(n_eligible),
#     cumulative_admitted = sum(cumulative_admitted),
#     cumulative_discharged = sum(cumulative_discharged),
#     total_required_hours = sum(total_required_hours),
#     cumulative_hours_provided = sum(cumulative_hours_provided),
#     .groups = "drop"
#   ) %>%
#   mutate(
#     pct_cumulative_admitted =
#       cumulative_admitted / n_eligible * 100,
#     
#     pct_cumulative_discharged =
#       cumulative_discharged / n_eligible * 100,
#     
#     workload_coverage =
#       cumulative_hours_provided / total_required_hours * 100
#   )
# 
# mod_conditions_regional <- mod_conditions_regional %>%
#   group_by(cond_spec, Step) %>%
#   mutate(
#     total_eligible = sum(n_eligible)
#   ) %>%
#   ungroup()
# 
# mod_conditions_regional <- mod_conditions_regional %>%
#   mutate(
#     pct_eligible = n_eligible / total_eligible * 100
#   )

# distretto

mod_conditions_regional <- mod_conditions %>%
  group_by(cond_spec, Step, distretto, condition) %>%
  summarise(
    n_eligible = sum(n_eligible),
    cumulative_admitted = sum(cumulative_admitted),
    cumulative_discharged = sum(cumulative_discharged),
    total_required_hours = sum(total_required_hours),
    cumulative_hours_provided = sum(cumulative_hours_provided),
    remaining_patients = remaining_patients,
    .groups = "drop"
  ) %>%
  mutate(
    pct_cumulative_admitted =
      cumulative_admitted / n_eligible * 100,
    
    pct_cumulative_discharged =
      cumulative_discharged / n_eligible * 100,
    
    workload_coverage =
      cumulative_hours_provided / total_required_hours * 100
  )

mod_conditions_regional <- mod_conditions_regional %>%
  group_by(cond_spec,distretto, Step) %>%
  mutate(
    total_eligible = sum(n_eligible),
    total_remaining = sum(remaining_patients)
  ) %>%
  ungroup()

mod_conditions_regional <- mod_conditions_regional %>%
  mutate(
    pct_eligible = n_eligible / total_eligible * 100,
    pct_remaing = total_remaining / total_eligible * 100
  )

df_capacity <- read.csv("df_capacity_nocond.csv", row.names = 1)
mod_conditions_regional <- mod_conditions_regional %>% 
  left_join(df_capacity[,c("distretto","spots_per_1000_patients","total_capacity")], by = "distretto" )

for (i in unique(mod_conditions_regional$distretto)) {

df <- mod_conditions_regional %>% filter(distretto == i)

p <- df %>%
  mutate(
    condition_label = paste0(
      recode(condition,
             "diab_only" = "Diabetes only",
             "hf_only" = "Heart failure only",
             "diab_hf" = "Diabetes and heart failure"),
      "\n",
      round(pct_eligible, 1), "% of eligible population"
    )
  ) %>%
  ggplot(aes(x = Step,
             y = pct_cumulative_discharged,
             color = cond_spec)) +
  geom_line() +
  facet_wrap(~ condition_label) +
  scale_y_continuous(
    limits = c(0, 100),
    labels = scales::label_percent(scale = 1)
  ) +
  scale_color_discrete(
    labels = c("max_spec" = "Max (vertical)",
               "min_spec" = "Min (vertical)",
               "no_spec" = "None (horizontal)")
  ) +
  labs(
    x = "Simulation step",
    y = "% amitted and discharged",
    color = "Specialization",
    title = paste0(gsub("_"," ",unique(df$distretto)), "; eligible: ", unique(df$total_eligible), ", ", 
                   round(df$total_eligible / 404770 * 100),"% eligible pop, ",
                   df$total_capacity, " capacity/hour, ",
                   round((df$spots_per_1000_patients),2), " spots x 1000 eligible")
  ) +
  theme_bw()
ggsave(filename = paste0("cond_distretto/",i,".jpg"), plot = p, width = 8, height = 4)
}

# across distretto

df_trend <- mod_conditions_regional %>%
  mutate(
    condition_label =
      recode(condition,
             "diab_only" = "Diabetes only\n~80%",
             "hf_only" = "Heart failure only\n~16%",
             "diab_hf" = "Diabetes and heart failure\n~4%")
  ) %>%
  group_by(Step, condition, cond_spec) %>%
  summarise(
    median_coverage = median(pct_cumulative_discharged, na.rm = TRUE),
    q25 = quantile(pct_cumulative_discharged, 0.25, na.rm = TRUE),
    q75 = quantile(pct_cumulative_discharged, 0.75, na.rm = TRUE),
    median_remaining = median(pct_remaing, na.rm = TRUE),
    condition_label = condition_label,
    .groups = "drop"
  )

df_trend %>%
  ggplot(aes(x = Step,
             y = median_coverage,
             color = cond_spec,
             fill = cond_spec)) +
  geom_ribbon(aes(ymin = q25, ymax = q75),
              alpha = 0.12, colour = NA) +
  geom_line(linewidth = 1) +
  facet_wrap(~ condition_label) +
  scale_y_continuous(
    limits = c(0, 100),
    labels = scales::label_percent(scale = 1)
  ) +
  scale_color_manual(
    aesthetics = c("colour", "fill"),
    values = c(
      "max_spec" = "red",
      "min_spec" = "green3",
      "no_spec" = "blue"
    ),
    labels = c(
      "max_spec" = "Vertical",
      "min_spec" = "Mixed",
      "no_spec" = "Horizontal"
    ),
    breaks = c("no_spec", "min_spec", "max_spec"),
    name = "Scenario"
  ) +
  labs(
    x = "Simulation step",
    y = "Median district health condition coverage",
    color = "Scenario",
    fill = "Scenario"
  ) +
  theme_bw() +
  theme(legend.position = "bottom")
ggsave("global_median.jpg", width = 8, height = 4)



# capacity group

capacity_groups <- mod_conditions_regional %>%
  distinct(distretto, spots_per_1000_patients) %>%
  mutate(
    capacity_group = ntile(spots_per_1000_patients, 3),
    capacity_group = factor(
      capacity_group,
      levels = 1:3,
      labels = c("Low capacity",
                 "Medium capacity",
                 "High capacity")
    )
  )

capacity_groups <- capacity_groups %>%
  group_by(capacity_group) %>%
  mutate(
    capacity_label = paste0(
      capacity_group, "\n", "≤",
      round(max(spots_per_1000_patients), 2),
      " spots per 1,000 patients"
    )
  ) %>%
  ungroup() %>%
  arrange(capacity_group) %>%
  mutate(
    capacity_label = factor(
      capacity_label,
      levels = unique(capacity_label)
    )
  )

df_capacity_trend <- mod_conditions_regional %>%
  mutate(
    condition_label =
      recode(condition,
             "diab_only" = "Diabetes only\n~80%",
             "hf_only" = "Heart failure only\n~16%",
             "diab_hf" = "Diabetes and heart failure\n~4%")
  ) %>%
  left_join(
    capacity_groups %>% select(distretto, capacity_group, capacity_label),
    by = "distretto"
  ) %>%
  group_by(Step, condition, cond_spec, capacity_group, capacity_label,condition_label) %>%
  summarise(
    median_coverage = median(pct_cumulative_discharged, na.rm = TRUE),
    q25 = quantile(pct_cumulative_discharged, 0.25, na.rm = TRUE),
    q75 = quantile(pct_cumulative_discharged, 0.75, na.rm = TRUE),
    .groups = "drop"
  )

df_capacity_trend %>%
  ggplot(aes(x = Step,
             y = median_coverage,
             color = cond_spec,
             fill = cond_spec)) +
  geom_ribbon(aes(ymin = q25, ymax = q75),
              alpha = 0.1, colour = NA) +
  geom_line(linewidth = 0.8) +
  facet_grid(capacity_label ~ condition_label) +
  scale_y_continuous(
    limits = c(0, 100),
    labels = scales::label_percent(scale = 1)
  ) +
  labs(
    x = "Simulation step",
    y = "Median district population coverage",
    color = "Specialization",
    fill = "Specialization"
  ) +
  scale_color_manual(
    aesthetics = c("colour", "fill"),
    values = c(
      "max_spec" = "red",
      "min_spec" = "green3",
      "no_spec" = "blue"
    ),
    labels = c(
      "max_spec" = "Vertical",
      "min_spec" = "Mixed",
      "no_spec" = "Horizontal"
    ),
    breaks = c("no_spec", "min_spec", "max_spec"),
    name = "Scenario"
  ) +
  theme_bw() +
  theme(legend.position = "bottom")
ggsave("sorted_capacity.jpg",width = 7, height = 7)

############

output <- read.csv("C:/Users/LENOVO/Desktop/cdc_abm/nuovi_dati/interaction/output.csv", sep = ";")

df_sint <- output %>% group_by(distretto, gender, age) %>%
  mutate(
    condition = case_when(
      diab == "yes" & hf == "yes" ~ "diab_hf",
      diab == "yes" & hf == "no" ~ "diab",
      diab == "no" & hf == "yes" ~ "hf",
      diab == "no" & hf == "no" ~ "no_disease"
    )
  )

df_sint %>%
#  filter(condition != "no_disease") %>%
  group_by(gender, age, condition) %>%
  summarise(value = sum(value), .groups = "drop") %>%
  group_by(gender, age) %>%
  mutate(
    total_population = sum(value),
    pct = value / total_population * 100
  ) %>%
  ungroup() %>%
  ggplot(aes(x = age, y = pct, fill = condition)) +
  geom_col(width = 0.9) +
  scale_fill_discrete(
    labels = c(
      "diab" = "Diabetes only",
      "diab_hf" = "Diabetes and\nheart failure",
      "hf" = "Heart failure only",
      "no_disease" = "Neither condition"
    )
  ) +
  scale_x_discrete(
    labels = c(
      "2039" = "20-39",
      "4059" = "40-59",
      "6079" = "60-79",
      "80plus" = "80 more"
    )
  ) +
  facet_wrap(~ gender,
             labeller = as_labeller(c(
               "female" = "Female",
               "male" = "Male"
             ))
             ) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1)
  ) +
  coord_flip() +
  labs(
    x = "Age group",
    y = "Percentage of whole population",
    fill = "Health condition"
  ) +
  theme_bw()
ggsave("synthpop.jpg", width = 6, height = 2.8, dpi = 300)

df_sint %>%
 filter(condition != "no_disease") %>%
  group_by(gender, age, condition) %>%
  summarise(value = sum(value), .groups = "drop") %>%
  group_by(gender, age) %>%
  mutate(
    total_population = sum(value),
    pct = value / total_population * 100
  ) %>%
  ungroup() %>%
  ggplot(aes(x = age, y = pct, fill = condition)) +
  geom_col(width = 0.9) +
  scale_fill_discrete(
    labels = c(
      "diab" = "Diabetes only",
      "diab_hf" = "Diabetes and\nheart failure",
      "hf" = "Heart failure only",
      "no_disease" = "Neither condition"
    )
  ) +
  scale_x_discrete(
    labels = c(
      "2039" = "20-39",
      "4059" = "40-59",
      "6079" = "60-79",
      "80plus" = "80 more"
    )
  ) +
  facet_wrap(~ gender,
             nrow = 2,
             labeller = as_labeller(c(
               "female" = "Female",
               "male" = "Male"
             ))
  ) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1)
  ) +
  coord_flip() +
  labs(
    x = "Age group",
    y = "Percentage of patients with either condition\n(404770/5236323)",
    fill = NULL
  ) +
  theme_bw() + 
  theme(legend.position = "bottom") +
  guides(
    fill = guide_legend(nrow = 2, byrow = TRUE) 
  )
ggsave("synthpop_diseased.jpg", width = 4, height = 4.8, dpi = 300)









###########
shapefile

cdc <- read_xlsx("CdC_Lazio_distretti_corr.xlsx")
cdc <- cdc %>% group_by(distretto) %>% count()
shape <- read_sf("distretti_allineato.shp")
shape <- shape %>% left_join(cdc, by = "distretto")

n_values <- sort(unique(na.omit(shape$n)))
n_positive <- n_values[n_values > 0]

colors <- c(
  "0" = "white",
  setNames(
    colorRampPalette(c("lightyellow", "orange", "darkred"))(
      length(n_positive)
    ),
    n_positive
  )
)

shape %>%
  mutate(n = tidyr::replace_na(n, 0)) %>%
  ggplot() +
  geom_sf(aes(fill = factor(n)), colour = "grey40") +
  coord_sf(expand = FALSE) + 
  scale_fill_manual(
    values = colors,
    name = "Number of CdC"
  ) +
  theme_bw()
ggsave("cdc_region.jpg", width = 7, height = 6, dpi = 300)

# 

df_sintmap <- output %>% group_by(distretto, gender, age) %>%
  mutate(
    condition = case_when(
      diab == "yes" & hf == "yes" ~ "diab_hf",
      diab == "yes" & hf == "no" ~ "diab",
      diab == "no" & hf == "yes" ~ "hf",
      diab == "no" & hf == "no" ~ "no_disease"
    )
  ) %>%
  filter(condition != "no_disease") %>%
  group_by(distretto, condition) %>%
  summarise(value = sum(value), .groups = "drop") %>%
  group_by(distretto) %>%
  mutate(
    total_population = sum(value),
    pct = value / total_population * 100
  )

shape <- shape %>% left_join(df_sintmap, by = "distretto")

shape %>%
  filter(condition == "diab") %>%
  ggplot() + 
  geom_sf(aes(fill = pct), colour = "grey40") +
    coord_sf(expand = FALSE) + 
  scale_fill_gradientn(
    colours = c("lightyellow", "orange", "red", "darkred"),
    labels = scales::label_percent(scale = 1),
    name = "Diabetes\nprevalence"
  ) +
  theme_bw() + 
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank()
  )

shape %>%
  filter(condition == "diab_hf") %>%
  ggplot() + 
  geom_sf(aes(fill = pct), colour = "grey40") +
  coord_sf(expand = FALSE) + 
  scale_fill_gradientn(
    colours = c("#FCFBFD", "#BCBDDC", "#807DBA", "#3F007D"),
    labels = scales::label_percent(scale = 1),
    name = "Comorbidity\nprevalence"
  ) +
  theme_bw() + 
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank()
  )

# df_capacity spots condition

cond_max <- read.csv("df_capacity_maxcond.csv", sep = ",")

cond_max %>%
  pivot_longer(
    cols = c(diab_only, hf_only, diab_hf),
    names_to = "condition",
    values_to = "capacity"
  ) %>%
  group_by(condition) %>%
  mutate(
    q1 = quantile(capacity, 0.25, na.rm = TRUE),
    q3 = quantile(capacity, 0.75, na.rm = TRUE),
    iqr = q3 - q1,
    outlier = capacity < (q1 - 1.5 * iqr) |
      capacity > (q3 + 1.5 * iqr),
    label = if_else(outlier, gsub("_"," ",distretto), NA_character_)
  ) %>%
  ungroup() %>%
  ggplot(aes(x = condition, y = capacity, fill = condition)) +
  geom_boxplot() +
  geom_text_repel(
    aes(label = label),
    size = 3,
    na.rm = TRUE,
    max.overlaps = Inf
  ) +
  scale_x_discrete(
    labels = c(
      "diab_only" = "Diabetes only",
      "hf_only" = "Heart failure only",
      "diab_hf" = "Diabetes and\nheart failure"
    )
  ) +
  scale_fill_manual(
    values = c(
      "diab_only" = "violet",
      "hf_only" = "darkorange",
      "diab_hf" = "brown"
    )
  ) +
  labs(
    x = "Health condition",
    y = "Number of dedicated spots"
  ) +
  theme_bw() +
  theme(legend.position = "none")
ggsave("max_spec_spots.jpg", height = 3, width = 4)


cond_min <- read.csv("df_capacity_mincond.csv", sep = ",")

cond_min %>%
  pivot_longer(
    cols = c(diab_only, hf_only, diab_hf),
    names_to = "condition",
    values_to = "capacity"
  ) %>%
  group_by(condition) %>%
  mutate(
    q1 = quantile(capacity, 0.25, na.rm = TRUE),
    q3 = quantile(capacity, 0.75, na.rm = TRUE),
    iqr = q3 - q1,
    outlier = capacity < (q1 - 1.5 * iqr) |
      capacity > (q3 + 1.5 * iqr),
    label = if_else(outlier, gsub("_"," ",distretto), NA_character_)
  ) %>%
  ungroup() %>%
  ggplot(aes(x = condition, y = capacity, fill = condition)) +
  geom_boxplot() +
  geom_text_repel(
    aes(label = label),
    size = 3,
    na.rm = TRUE,
    max.overlaps = Inf
  ) +
  scale_x_discrete(
    labels = c(
      "diab_only" = "Diabetes only",
      "hf_only" = "Heart failure only",
      "diab_hf" = "Diabetes and\nheart failure"
    )
  ) + 
  scale_fill_manual(
    values = c(
      "diab_only" = "violet",
      "hf_only" = "darkorange",
      "diab_hf" = "brown"
    )
  ) +
  labs(
    x = "Health condition",
    y = "Number of dedicated spots"
  ) +
  theme_bw() +
  theme(legend.position = "none")
ggsave("min_spec_spots.jpg", height = 3, width = 4)


cond_none <- read.csv("df_capacity_nocond.csv", sep = ",")

cond_none %>%
  ggplot(aes(
    x = reorder(gsub("_", " ", distretto), total_capacity),
    y = total_capacity,
    fill = total_capacity
  )) +
  geom_col() +
  scale_fill_gradientn(
    colours = c("lightyellow", "orange", "red", "darkred"),
    name = "Available spots/hour"
  ) +
  coord_flip() +
  labs(
    x = "District",
    y = "Available spots/hour"
  ) +
  theme_bw() +
  theme(legend.position = "none")
ggsave("no_spec_spots.jpg", height = 5, width = 4)





