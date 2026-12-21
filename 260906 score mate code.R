scorelibrary(tidyverse)
setwd("~/Desktop/score-mate")

# first make the score mate function as specified scoring in Table 2. Scoring will be 0 or 100 for atropine and orthokeratology
# for soft contacts, you get 100 for > 10 hrs, 75 for 8-10 hrs, 50 for 4-8 hrs, 25 for 0-4 hrs, 0 for not worn
# for spectacles, you get 100 for > 12 hrs, 75 for 8-12 hrs, 50 for 4-8 hrs, 25 for 0-4 hrs, 0 for not worn

score_mate <- function(modality, logged, treatment_used, wear_hours) {
  
  if (!logged) return(NA)
  
  if (modality == "Atropine") {
    return(ifelse(treatment_used, 100, 0))
  }
  
  if (modality == "Orthokeratology") {
    return(ifelse(treatment_used, 100, 0))
  }
  
  if (modality == "Soft CL") {
    if (wear_hours == 0) return(0)
    if (wear_hours < 4) return(25)
    if (wear_hours < 8) return(50)
    if (wear_hours < 10) return(75)
    return(100)
  }
  
  if (modality == "Spectacles") {
    if (wear_hours == 0) return(0)
    if (wear_hours < 4) return(25)
    if (wear_hours < 8) return(50)
    if (wear_hours < 12) return(75)
    return(100)
  }
}


set.seed(123)

# build experiments. This takes input as # of days, modality (right now no checking as to text labels), 
# log_adh is a probabilty of logging from 0 to 100% of the number of days logged
# treat_adh is a probability of adherence to treatment for 0% to 100% of days used
# wear_hrs is average number of hours treatment worn (for soft CL and spectacles), with a standard deviation default 1

simulate_data <- function(days, modality, log_adh, treat_adh, wear_hrs, standdev=1) {
  if (days > 0) {tmpdf <- data.frame(day = 1:days)} else {return(NA)}
  tmpdf$modality = modality
  if ((log_adh > 0) & (log_adh < 101)) { 
    tmpdf$logged = rbinom(n = days, size = 1, prob = log_adh/100) == 1}
    else { return(NA) }
  if ((treat_adh > 0) & (treat_adh < 101)) {
    tmpdf$treatment_used = rbinom(n = days, size = 1, prob = treat_adh/100) == 1 }
    else { return(NA) }
  if (wear_hrs < 14) {
    tmpdf$wear_hours <- round(rnorm(days, mean = wear_hrs, sd = standdev), 1)
  } else (return(NA))
  tmpdf[!tmpdf$treatment_used, 5] <- 0
  tmpdf[!tmpdf$logged,4:5] <- NA
  tmpdf$wear_hours[tmpdf$wear_hours < 0] <- 0
  tmpdf$wear_hours[tmpdf$wear_hours > 24] <- 24
  tmpdf$wear_hours[tmpdf$modality == "Atropine"] <- NA
  tmpdf$wear_hours[tmpdf$modality == "Orthokeratology"] <- NA
  tmpdf$score_mate <- mapply(score_mate, tmpdf$modality, tmpdf$logged, tmpdf$treatment_used, tmpdf$wear_hours)
  return(tmpdf)
}

data_sum <- function(score_mate) {
  list(
    mate = mean(score_mate, na.rm=TRUE),
    log_pct = 100 * sum(!is.na(score_mate)) / length(score_mate)
  ) }

# simulate 100 trials of each situation

atr_highadh <- simulate_data(days = 30, modality = "Atropine", log_adh = 100, treat_adh = 100, wear_hrs = 0)
data_sum(atr_highadh$score_mate)
write_csv(atr_highadh, "260905 atropine high adherence.csv")

atr_misseddoses <- simulate_data(days = 30, modality = "Atropine", log_adh = 100, treat_adh=80, wear_hrs = 0)
data_sum(atr_misseddoses$score_mate)
write_csv(atr_misseddoses, "260905 atropine missed doses.csv")

atr_inclog <- simulate_data(days = 30, modality = "Atropine", log_adh = 70, treat_adh = 100, wear_hrs = 0)
data_sum(atr_inclog$score_mate)
write_csv(atr_misseddoses, "260905 atropine missed doses.csv")

scl_high <- simulate_data(days = 30, modality = "Soft CL", log_adh = 100, treat_adh = 100, wear_hrs = 12)
data_sum(scl_high$score_mate)
write_csv(scl_high, "260905 soft cl high adherence.csv")

scl_red <- simulate_data(days = 30, modality = "Soft CL", log_adh = 100, treat_adh = 100, wear_hrs = 5)
data_sum(scl_red$score_mate)
write_csv(scl_red, "260905 soft cl reduced adherence.csv")

ortho_red <- simulate_data(days = 30, modality = "Orthokeratology", log_adh = 100, treat_adh = 50, wear_hrs = 0)
data_sum(ortho_red$score_mate)
write_csv(ortho_red, "260905 ortho reduced adherence.csv")

spec_red <- simulate_data(days = 30, modality = "Spectacles", log_adh = 100, treat_adh = 100, wear_hrs = 9)
data_sum(spec_red$score_mate)
write_csv(spec_red, "260905 spectacles reduced adherence.csv")

# high variance of wear use
spec_highvar <- simulate_data(days = 30, modality = "Spectacles", log_adh = 100, treat_adh = 100, wear_hrs = 6, standdev = 5)
data_sum(spec_red$score_mate)
write_csv(spec_red, "260905 spectacles reduced adherence but high variance.csv")

# build a simulation of 100 trials of each
tmpdf <- data.frame(mate = NA, log_pct=NA)
for (i in 1:100) {
  atr_highadh <- simulate_data(days = 30, modality = "Atropine", log_adh = 100, treat_adh = 100, wear_hrs = 0)
  tmpdf <- rbind(tmpdf, data_sum(atr_highadh$score_mate))
}
tmpdf <- tmpdf[-1,]
resultsdf <- data.frame(condition = "Atropine High Adherence", 
                        mate = paste(round(mean(tmpdf$mate),2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2)), 
                        log_pct = paste(round(mean(tmpdf$log_pct), 2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2)))
  
tmpdf <- data.frame(mate = NA, log_pct=NA)
for (i in 1:100) {
  atr_misseddoses <- simulate_data(days = 30, modality = "Atropine", log_adh = 100, treat_adh=80, wear_hrs = 0)
  tmpdf <- rbind(tmpdf, data_sum(atr_misseddoses$score_mate))
}
tmpdf <- tmpdf[-1,]
resultsdf <- rbind(resultsdf, data.frame(condition = "Atropine Missed Doses", 
                        mate = paste(round(mean(tmpdf$mate),2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2)), 
                        log_pct = paste(round(mean(tmpdf$log_pct), 2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2))))


tmpdf <- data.frame(mate = NA, log_pct=NA)
for (i in 1:100) {
  atr_inclog <- simulate_data(days = 30, modality = "Atropine", log_adh = 70, treat_adh = 100, wear_hrs = 0)
  tmpdf <- rbind(tmpdf, data_sum(atr_inclog$score_mate))
}
tmpdf <- tmpdf[-1,]
resultsdf <- rbind(resultsdf, data.frame(condition = "Atropine Reduced Logging Adherence", 
                                         mate = paste(round(mean(tmpdf$mate),2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2)), 
                                         log_pct = paste(round(mean(tmpdf$log_pct), 2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2))))

tmpdf <- data.frame(mate = NA, log_pct=NA)
for (i in 1:100) {
  scl_high <- simulate_data(days = 30, modality = "Soft CL", log_adh = 100, treat_adh = 100, wear_hrs = 12)
  tmpdf <- rbind(tmpdf, data_sum(scl_high$score_mate))
}
tmpdf <- tmpdf[-1,]
resultsdf <- rbind(resultsdf, data.frame(condition = "Soft CL High Adherence", 
                                         mate = paste(round(mean(tmpdf$mate),2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2)), 
                                         log_pct = paste(round(mean(tmpdf$log_pct), 2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2))))

tmpdf <- data.frame(mate = NA, log_pct=NA)
for (i in 1:100) {
  scl_red <- simulate_data(days = 30, modality = "Soft CL", log_adh = 100, treat_adh = 100, wear_hrs = 5)
  tmpdf <- rbind(tmpdf, data_sum(scl_red$score_mate)) }
tmpdf <- tmpdf[-1,]
resultsdf <- rbind(resultsdf, data.frame(condition = "Soft CL Reduced Use", 
                                         mate = paste(round(mean(tmpdf$mate),2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2)), 
                                         log_pct = paste(round(mean(tmpdf$log_pct), 2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2))))

tmpdf <- data.frame(mate = NA, log_pct=NA)
for (i in 1:100) {
  ortho_red <- simulate_data(days = 30, modality = "Orthokeratology", log_adh = 100, treat_adh = 50, wear_hrs = 0)
  tmpdf <- rbind(tmpdf, data_sum(ortho_red$score_mate)) }
tmpdf <- tmpdf[-1,]
resultsdf <- rbind(resultsdf, data.frame(condition = "Orthokeratology Reduced Treatment Adherence", 
                                         mate = paste(round(mean(tmpdf$mate),2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2)), 
                                         log_pct = paste(round(mean(tmpdf$log_pct), 2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2))))

tmpdf <- data.frame(mate = NA, log_pct=NA)
for (i in 1:100) {
  spec_red <- simulate_data(days = 30, modality = "Spectacles", log_adh = 100, treat_adh = 100, wear_hrs = 9)
  tmpdf <- rbind(tmpdf, data_sum(spec_red$score_mate)) }
tmpdf <- tmpdf[-1,]
resultsdf <- rbind(resultsdf, data.frame(condition = "Spectacles 9 hrs use", 
                                         mate = paste(round(mean(tmpdf$mate),2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2)), 
                                         log_pct = paste(round(mean(tmpdf$log_pct), 2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2))))

tmpdf <- data.frame(mate = NA, log_pct=NA)
for (i in 1:100) {
  spec_red <- simulate_data(days = 30, modality = "Spectacles", log_adh = 100, treat_adh = 100, wear_hrs = 9, standdev = 5)
  tmpdf <- rbind(tmpdf, data_sum(spec_red$score_mate)) }
tmpdf <- tmpdf[-1,]
resultsdf <- rbind(resultsdf, data.frame(condition = "Spectacles 9 hrs use high variance", 
                                         mate = paste(round(mean(tmpdf$mate),2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2)), 
                                         log_pct = paste(round(mean(tmpdf$log_pct), 2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2))))

tmpdf <- data.frame(mate = NA, log_pct=NA)
for (i in 1:100) {
  spec_red <- simulate_data(days = 30, modality = "Spectacles", log_adh = 100, treat_adh = 80, wear_hrs = 8, standdev = 5)
  tmpdf <- rbind(tmpdf, data_sum(spec_red$score_mate)) }
tmpdf <- tmpdf[-1,]
resultsdf <- rbind(resultsdf, data.frame(condition = "Spectacles reduced adherence 8 hrs use high variance", 
                                         mate = paste(round(mean(tmpdf$mate),2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2)), 
                                         log_pct = paste(round(mean(tmpdf$log_pct), 2), "±", round(sd(tmpdf$mate)/sqrt(nrow(tmpdf)), 2))))

write_csv(resultsdf, "260906 100 trial simulation of data.csv")
