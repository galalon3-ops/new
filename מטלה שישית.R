library(ggplot2)
library(dplyr)
files = list.files(path= "C:/Users/galal/Downloads/stroop_data")
df = data.frame()
for (i in files) {
  file = read.csv(file.path("C:/Users/galal/Downloads/stroop_data",i))
  df = rbind(df,file)
}
participants_number = length (unique(df$subject))
condition_number = length (unique(df$condition))

missing_values = sum (is.na(df$rt))
all_rt = length (df$rt)
percentage = (missing_values/all_rt)*100

ggplot(filter(df, condition == "congruent"), aes(x = rt)) +
  geom_histogram()

ggplot(filter(df, condition == "incongruent"), aes(x = rt)) +
  geom_histogram()

outliers = function(rt) {
  mean1 = mean(rt, na.rm = TRUE)
  sd1 = sd(rt, na.rm = TRUE)
  mean_plus_two_sd = mean1 + (2 * sd1)
  vector = ifelse(!is.na(rt) & rt > mean_plus_two_sd, TRUE, FALSE)
  return(vector)
}

participants_list = unique(df$subject)

for (p in participants_list) {
  participant_df = filter(df, df$subject == p)
  rt_vec = participant_df$rt
  outliers_result = outliers(rt_vec)
  df$is_outlier[df$subject == p] = outliers_result
}

print (sum(df$is_outlier))

ggplot(filter(df, is_outlier == FALSE & condition == "congruent"), aes(x = rt)) +
  geom_histogram()
ggplot(filter(df, is_outlier == FALSE & condition == "incongruent"), aes(x = rt)) +
  geom_histogram()



