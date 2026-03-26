# 57001000 Cognitive Modeling in Psychology
# Sahadsawat Khamsuk 4000595

# set a working directory
setwd(...)

# load the data for eye movements during reading for 50 simulated participants
load("data_sentence_reading_long.RData")

## create a dataframe to store empirical data (mean, sd, and lag-1 autocorrelation) of each participant's fixation for each sentence

# summarise mean, SD, and lag-1 autocorrelation
library(dplyr)
empirical_results <- df_long %>%
  group_by(participant, sentence) %>%
  summarise(
    fixation_mean = mean(value, na.rm = TRUE),
    fixation_sd  = sd(value, na.rm = TRUE),
    lag1_cor = cor(value[-length(value)], value[-1]),
    .groups = 'drop'
  )

cor_list_empirical = empirical_results$lag1_cor
hist(cor_list_empirical)

# -----------------------------------------------------------------------------

## take into accounts the lexical effects: word frequency and word length

cor.test(df_long$value, df_long$log_freq)    # -0.4904578 with p-value < 2.2e-16
cor.test(df_long$value, df_long$word_length) #  0.6068889 with p-value < 2.2e-16

# run an LLM with the random effect of participant, also assuming that the effects of frequency and length might also vary by participants

library(lmerTest)
library(lme4)

model1 = lmer(value ~ log_freq + word_length + (1 + log_freq + word_length | participant + sentence), data = df_long)
summary(model1) # there are significant effects of frequency (negative) and length (positive) on fixation duration

beta = fixef(model1) # store fixed effects
ranef_part = ranef(model1)$participant # store random effects of each participant
ranef_sent = ranef(model1)$sentence #  store random effects of each sentence
parameter_sd = sigma(model1) # store sd of the residuals, the variance that the model does not explain

# -----------------------------------------------------------------------------

## model the data with the normal distribution

cor_list_norm <- NULL
sd_model_norm <- NULL

# loop over each row in empirical_results (each participant × sentence)
for (i in 1:nrow(empirical_results)) {
  
  p <- empirical_results$participant[i]
  s <- empirical_results$sentence[i]
  
  # subset data for this participant and sentence
  data_ps <- df_long[df_long$participant == p & df_long$sentence == s, ]
  
  # compute predicted mean using fixed effects + random effects for participant and sentence
  parameter_mean <- 
    (beta["(Intercept)"] + ranef_part[p, "(Intercept)"] + ranef_sent[s, "(Intercept)"]) +
    (beta["log_freq"]    + ranef_part[p, "log_freq"]    + ranef_sent[s, "log_freq"])    * data_ps$log_freq +
    (beta["word_length"] + ranef_part[p, "word_length"] + ranef_sent[s, "word_length"]) * data_ps$word_length
  
  # simulate eye movements with residual SD from the model
  eye_move_model_norm <- rnorm(length(parameter_mean), parameter_mean, parameter_sd)
  
  # compute lag-1 autocorrelation and SD
  cor_list_norm[i] <- cor(eye_move_model_norm[-length(eye_move_model_norm)], eye_move_model_norm[-1])
  sd_model_norm[i] <- sd(eye_move_model_norm)
}

hist(cor_list_norm)
hist(sd_model_norm)

hist(cor_list_empirical,
     breaks = 20,
     col = rgb(1, 0, 0, 0.4),
     xlim = range(c(cor_list_empirical, cor_list_norm)),
     main = "Lag-1 autocorrelation",
     xlab = "Lag-1 correlation")

hist(cor_list_norm,
     breaks = 20,
     col = rgb(0, 0, 1, 0.4),
     add = TRUE)

legend("topright",
       legend = c("Empirical", "Simulated"),
       fill = c(rgb(1,0,0,0.4), rgb(0,0,1,0.4)))

# -----------------------------------------------------------------------------

# calculate the RMSD of the lag-1 autocorrelations

rmsd_cor <- sqrt(mean((cor_list_empirical - cor_list_norm)^2))

# the RMSD is 0.586                 