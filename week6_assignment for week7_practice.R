
# R course for beginners
# Week 6


#### UPLOAD & MERGE FILES ####

# 1. Load & Merge stroop files
files = list.files()
stroop_all = data.frame()

for (f in files) {
  temp = read.csv(f)
  stroop_all = rbind(stroop_all, temp)
}

# 2. Count subjects & conditions
length(unique(stroop_all$subject))
length(unique(stroop_all$condition))
unique(stroop_all$condition)

# 3. Count NA RT
sum(is.na(stroop_all$rt))

length(stroop_all$rt)
sum(is.na(stroop_all$rt)) / length(stroop_all$rt) * 100

# 4. Histograms for conditions
rt_congruent = stroop_all$rt[stroop_all$condition == "congruent"]
rt_incongruent = stroop_all$rt[stroop_all$condition == "incongruent"]

hist(rt_congruent, main = "RT – Congruent", xlab = "Reaction Time", ylab = "Frequency")
hist(rt_incongruent, main = "RT – Incongruent", xlab = "Reaction Time", ylab = "Frequency")


#### DATA CLEANING & OUTLIERS #####

# 1. Create function outliers RT
mark_rt_outliers = function(rt_vector) {
  rt_mean = mean(rt_vector, na.rm = TRUE)
  rt_sd = sd(rt_vector, na.rm = TRUE)
  rt_outlier = rt_vector > (rt_mean + 2 * rt_sd)
  return(rt_outlier)
}

# 2. Mark RT outliers per subject
all_outliers <- c()

for (subject in unique(stroop_all$subject)) {
  rt_subject = stroop_all$rt[stroop_all$subject == subject]
  subject_outliers = mark_rt_outliers(rt_subject)
  all_outliers = c(all_outliers, subject_outliers)
}
stroop_all$outlier = all_outliers


#### DISPLAY DATA ####

# 1. Count outliers per subject
for (subj in unique(stroop_all$subject)) { 
  count_outliers = sum(stroop_all$outlier[stroop_all$subject == subj])
  print(paste("subject", subj, ":", count_outliers, "outliers"))
}

# 2. Histograms for conditions no outliers
clean_data = stroop_all[stroop_all$outlier == FALSE, ]

rt_congruent_clean = clean_data$rt[clean_data$condition == "congruent"]
rt_incongruent_clean = clean_data$rt[clean_data$condition == "incongruent"]

hist(rt_congruent_clean,main = "RT – Congruent (without outliers)", xlab = "Reaction Time", ylab = "Frequency")
hist(rt_incongruent_clean,main = "RT – Incongruent (without outliers)", xlab = "Reaction Time", ylab = "Frequency")