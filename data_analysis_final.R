source("data_prep.R")

library(tidyverse)
library(broom)
library(lmtest)
library(sandwich)

dir.create("output", showWarnings = FALSE)

adhoc_list <- c("Uzbekistan", "Kyrgyzstan", "Guatemala", "Suriname", "Kuwait")

m_suicides <- pooled_ar %>%
  filter(Sex == 1) %>%
  rename(m_suic = total_suicides) %>%
  select(Country, m_suic)

f_suicides <- pooled_ar %>%
  filter(Sex == 2) %>%
  rename(f_suic = total_suicides) %>%
  select(Country, f_suic)

predictor_df <- updtmodel_df %>%
  select(iso3, gini, divorce_rate, alc_gap)


#===============================================================================
#EDA
#===============================================================================

# Graphs
#===============================================================================
p_ratio <- ggplot(updtmodel_df, aes(x = ratio)) +
  geom_histogram(bins = 15, fill = "steelblue", color = "white") +
  labs(x = "Male-to-female suicide rate ratio", y = "Number of countries")

p_log <- ggplot(updtmodel_df, aes(x = log_ratio)) +
  geom_histogram(bins = 15, fill = "steelblue", color = "white") +
  labs(x = "Log male-to-female suicide rate ratio", y = "Number of countries")

p_box <- ggplot(updtmodel_df, aes(x = post_socialist, y = log_ratio)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7, outlier.shape = NA) +
  geom_jitter(width = 0.15) +
  scale_x_discrete(labels = c("FALSE" = "Other", "TRUE" = "Post-socialist")) +
  labs(x = NULL, y = "Log male-to-female suicide rate ratio")

p_gini <- ggplot(updtmodel_df, aes(x = gini, y = log_ratio)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Gini index (disposable income, 2017-2019)",
       y = "Log male-to-female suicide rate ratio")

p_alc <- ggplot(updtmodel_df, aes(x = alc_gap, y = log_ratio)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Heavy episodic drinking gap (male minus female, %)",
       y = "Log male-to-female suicide rate ratio")

p_div <- ggplot(updtmodel_df, aes(x = divorce_rate, y = log_ratio)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Crude divorce rate (per 1,000 population)",
       y = "Log male-to-female suicide rate ratio")

p_ratio
p_log
p_box
p_gini
p_alc
p_div

ggsave("output/fig1_ratio_hist.png",     plot = p_ratio, width = 6, height = 4, dpi = 300)
ggsave("output/fig2_log_ratio_hist.png", plot = p_log,   width = 6, height = 4, dpi = 300)
ggsave("output/fig3_post_socialist.png", plot = p_box,   width = 6, height = 4, dpi = 300)
ggsave("output/fig4_gini.png",           plot = p_gini,  width = 6, height = 4, dpi = 300)
ggsave("output/fig5_alc_gap.png",        plot = p_alc,   width = 6, height = 4, dpi = 300)
ggsave("output/fig6_divorce.png",        plot = p_div,   width = 6, height = 4, dpi = 300)


# Tests
#===============================================================================
cor.test(updtmodel_df$divorce_rate, updtmodel_df$log_ratio, method = "pearson")
cor.test(updtmodel_df$divorce_rate, updtmodel_df$log_ratio, method = "spearman")

cor.test(updtmodel_df$alc_gap, updtmodel_df$log_ratio, method = "pearson")
cor.test(updtmodel_df$alc_gap, updtmodel_df$log_ratio, method = "spearman")

cor.test(updtmodel_df$gini, updtmodel_df$log_ratio, method = "pearson")
cor.test(updtmodel_df$gini, updtmodel_df$log_ratio, method = "spearman")

t.test(log_ratio ~ post_socialist, data = updtmodel_df)
wilcox.test(log_ratio ~ post_socialist, data = updtmodel_df, conf.int = TRUE)

updtmodel_df %>%
  select(post_socialist, alc_gap, divorce_rate, gini) %>%
  mutate(post_socialist = as.numeric(post_socialist)) %>%
  cor(use = "complete.obs")


#===============================================================================
#Main model
#===============================================================================
main_model <- lm(log_ratio ~ post_socialist + alc_gap + gini + divorce_rate, data = updtmodel_df)
summary(main_model)
confint(main_model)

car::Anova(main_model, type = 2)
car::vif(main_model)

png("output/fig7_diagnostics.png", width = 8, height = 8, units = "in", res = 300)
par(mfrow = c(2, 2))
plot(main_model)
dev.off()
par(mfrow = c(1, 1))


# Leave-one-country-out
#===============================================================================
cc_df <- updtmodel_df %>%
  drop_na(log_ratio, divorce_rate, alc_gap, gini, post_socialist)

loco_results <- list()
for (i in 1:nrow(cc_df)) {
  train <- cc_df[-i, ]
  fit <- lm(log_ratio ~ gini + post_socialist + alc_gap + divorce_rate, data = train)
  loco_results[[i]] <- tibble(dropped = cc_df$name[i], !!!coef(fit))
}
loco_table <- bind_rows(loco_results)

loco_table %>%
  summarise(across(-dropped, list(min = min, max = max)))


#===============================================================================
#Sensitivity sets
#===============================================================================
flagged_df <- cc_df %>%
  select(-any_of(c("m_suic", "f_suic", "low_female_count", "who_adhoc"))) %>%
  left_join(m_suicides, by = "Country") %>%
  left_join(f_suicides, by = "Country") %>%
  mutate(low_female_count = f_suic < 20,
         who_adhoc        = name %in% adhoc_list)

flagged_df %>% filter(low_female_count) %>% select(name, m_suic, f_suic)
flagged_df %>% filter(who_adhoc) %>% select(name)

set_a <- flagged_df %>% filter(!low_female_count)
set_b <- flagged_df %>% filter(!who_adhoc)
set_c <- flagged_df %>% filter(!(low_female_count | who_adhoc))

set_d <- country_use %>%
  mutate(post_socialist = name %in% post_soc_list) %>%
  left_join(predictor_df, by = "iso3") %>%
  drop_na(log_ratio, post_socialist, alc_gap, gini, divorce_rate)

set_d %>% filter(!Tier %in% c("High", "Medium")) %>% select(name, Tier)

set_germany <- cc_df %>%
  mutate(post_socialist = post_socialist | name == "Germany")

set_no_uzb <- cc_df %>% filter(name != "Uzbekistan")

datasets <- list(
  "Main"          = cc_df,
  "A"             = set_a,
  "B"             = set_b,
  "C"             = set_c,
  "D"             = set_d,
  "Germany"       = set_germany,
  "No Uzbekistan" = set_no_uzb
)

model_coefs <- function(d) {
  fit <- lm(log_ratio ~ post_socialist + alc_gap + gini + divorce_rate, data = d)
  tidy(fit) %>%
    mutate(n = nobs(fit))
}

all_results <- datasets %>%
  lapply(model_coefs) %>%
  bind_rows(.id = "set")
all_results


#===============================================================================
#Weighted model
#===============================================================================
weighted_df <- flagged_df %>%
  mutate(w = 1 / (1/m_suic + 1/f_suic))

weighted_model <- lm(log_ratio ~ gini + post_socialist + alc_gap + divorce_rate,
                     data = weighted_df, weights = w)
summary(weighted_model)


#===============================================================================
#Robust standard errors
#===============================================================================
main_cc <- lm(log_ratio ~ post_socialist + alc_gap + gini + divorce_rate, data = cc_df)

bptest(main_cc)

robust_se <- coeftest(main_cc, vcov = vcovHC(main_cc, type = "HC3"))
robust_se

robust_ci <- coefci(main_cc, vcov = vcovHC(main_cc, type = "HC3"))
robust_ci


#===============================================================================
#Bootstrap
#===============================================================================
set.seed(499)
n_boot <- 2000
boot_results <- list()

for (b in 1:n_boot) {
  rows <- sample(1:nrow(cc_df), replace = TRUE)
  boot_data <- cc_df[rows, ]
  fit <- lm(log_ratio ~ post_socialist + alc_gap + gini + divorce_rate, data = boot_data)
  boot_results[[b]] <- tibble(!!!coef(fit))
}

boot_table <- bind_rows(boot_results)

boot_ci <- boot_table %>%
  pivot_longer(everything(), names_to = "term", values_to = "estimate") %>%
  group_by(term) %>%
  summarise(lower  = quantile(estimate, 0.025, na.rm = TRUE),
            median = median(estimate, na.rm = TRUE),
            upper  = quantile(estimate, 0.975, na.rm = TRUE),
            .groups = "drop")
boot_ci


#===============================================================================
#Male and female models
#===============================================================================
male_model   <- lm(log(male_rate)   ~ post_socialist + alc_gap + gini + divorce_rate, data = cc_df)
female_model <- lm(log(female_rate) ~ post_socialist + alc_gap + gini + divorce_rate, data = cc_df)

summary(male_model)
summary(female_model)

sex_table <- tibble(term       = names(coef(main_cc)),
                    male       = coef(male_model),
                    female     = coef(female_model),
                    difference = coef(male_model) - coef(female_model),
                    log_ratio  = coef(main_cc))
sex_table


#===============================================================================
#Save
#===============================================================================
saveRDS(updtmodel_df,   "output/updtmodel_df.rds")
saveRDS(cc_df,          "output/cc_df.rds")
saveRDS(flagged_df,     "output/flagged_df.rds")

saveRDS(main_model,     "output/main_model.rds")
saveRDS(weighted_model, "output/weighted_model.rds")
saveRDS(male_model,     "output/male_model.rds")
saveRDS(female_model,   "output/female_model.rds")

saveRDS(all_results,    "output/sensitivity_table.rds")
saveRDS(loco_table,     "output/loco_table.rds")
saveRDS(boot_ci,        "output/boot_ci.rds")
saveRDS(robust_se,      "output/robust_se.rds")

write_csv(all_results,  "output/sensitivity_table.csv")
write_csv(boot_ci,      "output/boot_ci.csv")
write_csv(loco_table,   "output/loco_table.csv")
write_csv(sex_table,    "output/sex_table.csv")