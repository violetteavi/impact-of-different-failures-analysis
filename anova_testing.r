library(dplyr)
library(broom)
#install.packages("emmeans")
library(emmeans)


# Load study data and split into success, failure
study_data <- read.csv(file="all_study_data.csv",head=TRUE,sep=",")
# summary(study_data)

diff_df <- study_data %>%
  select(Anonymized.ID, condition, WeightedBet1, WeightedBet2, WeightedBet3, WeightedBet4) %>%
  mutate(
    BetDiff21 = WeightedBet2 - WeightedBet1,
    BetDiff41 = WeightedBet4 - WeightedBet1,
    BetDiff32 = WeightedBet3 - WeightedBet2,
  )

# summary(diff_df)
success_data <- diff_df %>%
  filter(condition %in% c("Lapse+Success", "Mistake+Success(Thermos)", "Mistake+Success(Stapler)", "Mistake+Success(Marker)", "Slip+Success", "Success"))
# summary(success_data)
failure_data <- diff_df %>%
  filter(condition %in% c("Lapse", "Mistake(Thermos)", "Mistake(Stapler)", "Mistake(Marker)", "Slip"))

# Check that the data split properly
#print("All conditions")
#print(unique(as.vector(as.matrix(study_data$condition))))
#print("Success conditions")
#print(unique(as.vector(as.matrix(success_data$condition))))
#print("Failure conditions")
#print(unique(as.vector(as.matrix(failure_data$condition))))


#bet_diff_21_success = success_data$WeightedBet2 - success_data$WeightedBet1
#bet_diff_21_failure = failure_data$WeightedBet2 - failure_data$WeightedBet1
#summary(bet_diff_21_success)
#summary(bet_diff_21_failure)

sink("anova_output_2.txt")

print("------------- Overall comparison of success, failure, bet2 - bet1 (t-test) -------------")
bet_diff_21_fs_ttest <- t.test(success_data$BetDiff21, failure_data$BetDiff21, var.equal = FALSE)
print(bet_diff_21_fs_ttest)

print(summary(success_data$BetDiff21))
print(sd(success_data$BetDiff21))
print(summary(failure_data$BetDiff21))
print(sd(failure_data$BetDiff21))

print("------------- Comparing bet diff 21 for all failure by condition (anova) -------------")
bet_diff_21_fail_anova <- aov(BetDiff21 ~ condition, data = failure_data)
print(summary(bet_diff_21_fail_anova))
print(summary(emmeans(bet_diff_21_fail_anova, ~ condition)))

print("------------- Comparing bet diff 32 for all failure by condition (anova) -------------")
bet_diff_32_fail_anova <- aov(BetDiff32 ~ condition, data = failure_data)
print(summary(bet_diff_32_fail_anova))

print("------------- Comparing bet diff 41 for all failure by condition (anova) -------------")
bet_diff_41_fail_anova <- aov(BetDiff41 ~ condition, data = failure_data)
print(summary(bet_diff_41_fail_anova))

print("------------- Comparing bet diff 21 for all success by condition (anova) -------------")
bet_diff_21_success_anova <- aov(BetDiff21 ~ condition, data = success_data)
print(summary(bet_diff_21_success_anova))
print(summary(emmeans(bet_diff_21_success_anova, ~ condition)))

print("------------- Comparing bet1 for all failure by condition (anova) -------------")
bet1_failure_anova <- aov(WeightedBet1 ~ condition, data = failure_data)
print(summary(bet1_failure_anova))

print("------------- Comparing bet4 for all failure by condition (anova) -------------")
bet4_failure_anova <- aov(WeightedBet4 ~ condition, data = failure_data)
print(summary(bet4_failure_anova))

print("------------- Comparing bet1 for failure and success by condition (anova) -------------")
bet1_all_anova <- aov(WeightedBet1 ~ condition, data = study_data)
print(summary(bet1_all_anova))

print("------------- Comparing bet4 for failure and success by condition (anova) -------------")
bet4_all_anova <- aov(WeightedBet4 ~ condition, data = study_data)
print(summary(bet4_all_anova))
#print(TukeyHSD(bet4_all_anova))

print("------------- Comparing bet4 for success by condition (anova) -------------")
bet4_success_anova <- aov(WeightedBet4 ~ condition, data = success_data)
print(summary(bet4_success_anova))

print("------------- Overall comparison of success, failure, bet4 (t-test) -------------")
bet4_fs_ttest <- t.test(success_data$WeightedBet4, failure_data$WeightedBet4, var.equal = TRUE)
print(bet4_fs_ttest)
print(summary(success_data$WeightedBet4))
print(sd(success_data$WeightedBet4))
print(summary(failure_data$WeightedBet4))
print(sd(failure_data$WeightedBet4))


print("------------- Pairwise t tests between bet2, bet1 for all conditions (t-test) -------------")
pairwise_t21 <- study_data %>% 
  group_by(condition) %>% 
  do(tidy(t.test(.$WeightedBet2, 
                 .$WeightedBet1, 
                 mu = 0, 
                 alt = "two.sided", 
                 paired = TRUE, 
                 conf.level = 0.95)))
print(pairwise_t21)

print("------------- Pairwise t tests between bet3, bet2 for all conditions (t-test) -------------")
pairwise_t32 <- study_data %>% 
  group_by(condition) %>% 
  do(tidy(t.test(.$WeightedBet3, 
                 .$WeightedBet2, 
                 mu = 0, 
                 alt = "two.sided", 
                 paired = TRUE, 
                 conf.level = 0.95)))
print(pairwise_t32)

print("------------- Pairwise t tests between bet4, bet1 for all conditions (t-test) -------------")
pairwise_t41 <- study_data %>% 
  group_by(condition) %>% 
  do(tidy(t.test(.$WeightedBet4, 
                 .$WeightedBet1, 
                 mu = 0, 
                 alt = "two.sided", 
                 paired = TRUE, 
                 conf.level = 0.95)))
print(pairwise_t41)


sink()

# Perform two-sample independent t-test (assuming unequal variances - Welch's t-test)
#two_sample_ttest_unequal_var <- t.test(group_a, group_b, var.equal = FALSE)

# Print results
#print(two_sample_ttest_equal_var)
#print(two_sample_ttest_unequal_var)
