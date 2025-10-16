#Database manipulation
setwd(r"()")
library(haven)
library(ggplot2)
library(dplyr)
data = read_dta("dataset_paper.dta")

#delete risks
data <- data[, !(names(data3) %in% paste0("risks", 1:31))]

#delete loss

data <- data %>%
  select(-starts_with("loss"))

#delete ypred

data <- data %>%
  select(-starts_with("ypred"))

#delete bpresseses from 1 to 9
data <- data[, !(names(data) %in% paste0("bpresses", 1:9))]

#delete other unused variables

data = data %>% 
  select(-rank, -charity, -bpressestest, -retaker, -batch, -treatment_algo,-treat_pfp,-treatment_ate, -treat_gain,-treat_gift,-treat_loss,-treat_rtf,-treat_social,-con_mean,-socialcomp_mean,-distance,-consistency,-ln_buttonpresses,-payout,-payout_alt,-supposed_treat,-exp1_hat,-retaker_hat)

data = data %>% 
  select(-gender)


#separate between experiments

data <- data %>%
  mutate(help = if_else(!is.na(treatment), 1, 0))

#eliminate variables before standardizing
data = data %>% 
  select(-conscientious2_r,-agreeable2_r,-emotionstab2_r,-open1_r,-extraversion1_r,-socialcomp2_r)

#reverse risk

data$risk1_r = 10 - data3$risk1_r

data = data %>% 
  rename(
    risk = risk1_r
  )


#standardize


trait_groups <- c(
  "conscientious", "agreeable", "emotionstab", "open", 
  "extraversion", "altruism", "competition", "socialcomp", "posreciprocity"
)


data <- data %>%
  group_by(help) %>%  # standardize within groups
  mutate(
    # Loop over each trait group
    across(
      .cols = matches(paste0("^(", paste(trait_groups, collapse="|"), ")")),
      .fns = scale,
      .names = "{.col}_z"
    ),
    # Compute composite for each trait group
    conscientious_sc   = rowMeans(across(starts_with("conscientious") & ends_with("_z")), na.rm = TRUE),
    agreeable_sc       = rowMeans(across(starts_with("agreeable") & ends_with("_z")), na.rm = TRUE),
    emotionstab_sc     = rowMeans(across(starts_with("emotionstab") & ends_with("_z")), na.rm = TRUE),
    open_sc            = rowMeans(across(starts_with("open") & ends_with("_z")), na.rm = TRUE),
    extraversion_sc    = rowMeans(across(starts_with("extraversion") & ends_with("_z")), na.rm = TRUE),
    altruism_sc        = rowMeans(across(starts_with("altruism") & ends_with("_z")), na.rm = TRUE),
    competition_sc     = rowMeans(across(starts_with("competition") & ends_with("_z")), na.rm = TRUE),
    socialcomp_sc      = rowMeans(across(starts_with("socialcomp") & ends_with("_z")), na.rm = TRUE),
    posreciprocity_sc  = rowMeans(across(starts_with("posreciprocity") & ends_with("_z")), na.rm = TRUE)
  ) %>%
  ungroup()

#delete intermediate variables

data = data %>% 
  select(-conscientious1,-conscientious2,-conscientious3,-conscientious4,-conscientious1_z,-conscientious2_z,-conscientious3_z,-conscientious4_z)

data = data %>% 
  select(-agreeable1,-agreeable2,-agreeable1_z,-agreeable2_z)

data = data %>% 
  select(-emotionstab1,-emotionstab2,-emotionstab1_z,-emotionstab2_z)

data = data %>% 
  select(-open2,-open1,-open2_z,-open1_z)

data = data %>% 
  select(-extraversion2,-extraversion1,-extraversion2_z,-extraversion1_z)

data = data %>% 
  select(-altruism1,-altruism2,-altruism1_z,-altruism2_z)

data = data %>% 
  select(-posreciprocity1,-posreciprocity2,-posreciprocity1_z,-posreciprocity2_z)

data = data %>% 
  select(-socialcomp1,-socialcomp3,-socialcomp2,-socialcomp1_z,-socialcomp3_z,-socialcomp2_z)

data = data %>% 
  select(-competition1,-competition2,-competition3,-competition4,-competition1_z,-competition2_z,-competition3_z,-competition4_z)


#standardize risk


data$zrisk_av <- scale(data$risk)

data = data %>% 
  select(-risk)


#remove people who have done the test twice

data3 <- data3 %>%
  arrange(id, help) %>%  
  group_by(id) %>%      
  slice(1) %>%                 
  ungroup()

#remove help
data = data %>% 
  select(-help)

#remove treatment(help)
data = data %>% 
  select(-treatment)

#remove extra var
data = data %>% 
  select(-round2)

#removed unused education variables
data = data %>% 
  select(-somecollege,-education)


#categorize treatment

data <- data %>%
  mutate(incentive_squeme = case_when(
    treat == 1 ~ "Pay for Performance (PfP)",
    treat == 2 ~ "Bonus Gain",
    treat == 3 ~ "Gift & Goal",
    treat == 4 ~ "Bonus Loss",
    treat == 5 ~ "Real-time Rank Feedback",
    treat == 6 ~ "Social PfP",
    treat == 7 ~ "Control",
    TRUE ~ NA_character_  # in case of missing/other values
  ))

data = data %>% 
  select(-treat)

#fix typo

data <- data %>%
  rename(incentive_scheme = incentive_squeme)


#Categorize productivity 

data = data %>% 
  mutate(productivity_group = ntile(buttonpresses, 3))

data = data %>% 
  mutate(productivity_group = case_when(
    productivity_group == 1 ~ "Low",
    productivity_group == 2 ~ "Medium",
    productivity_group == 3 ~ "High"
  ))

#remove buttonpresses

data = data %>% 
  select(-buttonpresses)



#export final table


write.csv(data, "final_dataset_exp1.csv", row.names = FALSE)



#Build graph
cuts = quantile(data3$buttonpresses, probs = c(1/3, 2/3), na.rm = TRUE)

ggplot(data3, aes(x = buttonpresses)) +
  geom_density(fill = "skyblue", alpha = 0.5) + 
  geom_vline(xintercept = cuts, color = "red", linetype = "dashed") +
  labs(x = "Value",
       y = "Density") +
  theme_minimal() + 


ggsave("my_plot.png", plot = p, width = 16, height = 6, dpi = 300)








