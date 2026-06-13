library(lme4)
library(rio)
library(sandwich)
library(lmtest)
library(lubridate)
library(survival)
library(ggsurvfit)
library(ggfortify)
library(readxl)
library(dplyr)
library(psych)
library(lubridate)
library(brglm)
#library(Hmisc)
library(jtools)
library(interactions)
library(ggplot2)
library(xtable)
library(stats)
library(Hmisc)
library(emmeans)
library(broom)



dyads <- import('rebel_dyads_full2.csv')
dyads$ccode_a <- as.factor(dyads$ccode_a)
dyads$kmdist <- scale(dyads$kmdist)
dyads$bdeadbest <- scale(dyads$bdeadbest)
dyads$gdppc_r <- scale(dyads$gdppc_r)
dyads$gdp_r <- scale(dyads$gdp_r)
dyads$gdp_a <- scale(dyads$gdp_a)
dyads$polyarchy_r <- scale(dyads$polyarchy_r)
dyads$v2x_polyarchy_a <- scale(dyads$v2x_polyarchy_a)
dyads$v2xlg_legcon_a <- scale(dyads$v2xlg_legcon_a)
dyads$v2x_cspart_a <- scale(dyads$v2x_cspart_a)
dyads$v2x_jucon_a <- scale(dyads$v2x_jucon_a)
  
dyads$pol_rg_int <- dyads$Pol_OrgGov + dyads$Pol_Elect + dyads$Pol_Gov + 
  dyads$Pol_Border + dyads$Pol_ID + dyads$Pol_PolWing + 
  dyads$Pol_Media + dyads$Pol_Constitution

dyads$pol_rg_ext <- dyads$Pol_AttemptIO + dyads$Pol_JoinIO + dyads$Pol_Embass

dyads$ext_count <- rowSums(dyads[, c("ext_x", "ext_p", "ext_y", "ext_w", 
                                   "ext_m", "ext_t", "ext_f", "ext_i", 
                                   "ext_l", "ext_o", "ext_u")], na.rm = TRUE)

model_1v <- zeroinfl(
  ext_count ~    territorial + rebel_count + marxist + bdeadbest  + roughterrain + rivalry + kmdist + contiguity
  | v2x_polyarchy_a + v2x_jucon_a + v2xlg_legcon_a + v2x_cspart_a  + gdp_a,
  data = dyads,
  dist = "negbin"
)

# coefficient plot ====
coefs_count <- model_1v$coefficients$count
coefs_zero <- model_1v$coefficients$zero


coefs <- model_1v$coefficients$count
vcov_names <- paste0("count_", names(coefs))
vcov_matrix <- vcov(model_1v)[vcov_names, vcov_names]
ses <- sqrt(diag(vcov_matrix))

z <- 1.96
ci_lower <- coefs - z * ses
ci_upper <- coefs + z * ses


coefs_count_table <- data.frame(
  term = names(coefs_count),
  estimate = unname(coefs_count),
  std_error = unname(ses),
  conf_low = unname(ci_lower),
  conf_high = unname(ci_upper)
)

coefs_count_table$term <- c('Константа','Контроль территории',
                            'Количество акторов','Марксизм',
                            'Количество смертей','Гористая местность',
                            'Вражда','Расстояние','Соседство')

# Plot: Count model
ggplot(coefs_count_table, aes(x = reorder(term, estimate), y = estimate)) +
  geom_point() +
  geom_errorbar(aes(ymin = conf_low, ymax = conf_high), width = 0.2) +
  coord_flip() +
  labs(title = "Результаты модели (счетная часть)", y = "Коэффициент", x = "") +
  theme_minimal()

ggsave("zinb_count_coef_plot.png", dpi = 500, width = 10, height = 6, units = "in")

coefs_zero <- model_1v$coefficients$zero


coefs <- model_1v$coefficients$zero
vcov_names <- paste0("zero_", names(coefs))
vcov_matrix <- vcov(model_1v)[vcov_names, vcov_names]
ses <- sqrt(diag(vcov_matrix))

z <- 1.96
ci_lower <- coefs - z * ses
ci_upper <- coefs + z * ses


coefs_zero_table <- data.frame(
  term = names(coefs_zero),
  estimate = unname(coefs_zero),
  std_error = unname(ses),
  conf_low = unname(ci_lower),
  conf_high = unname(ci_upper)
)

coefs_zero_table

coefs_zero_table$term <- c('Константа','Полиархия',
                            'Независимость судебной власти','Независимость законодательной власти',
                            'Свобода ассоциаций','ВВП интервента')
# Plot: Zero-inflation model (log-odds of being always-zero)
ggplot(coefs_zero_table, aes(x = reorder(term, estimate), y = estimate)) +
  geom_point(color = "red") +
  geom_errorbar(aes(ymin = conf_low, ymax = conf_high), width = 0.2, color = "red") +
  coord_flip() +
  labs(title = "Результаты модели (структутные нули)", y = "Коэффициент (отношение шансов)", x = "") +
  theme_minimal()

ggsave("zinb_zero_coef_plot.png", dpi = 500, width = 10, height = 6, units = "in")

ggplot(preds, aes(x = predicted, y = y)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Observed vs. Predicted Count (ZINB)",
       x = "Predicted count", y = "Observed count") +
  theme_minimal()


# Get probability of being a structural zero
model_1v$predicted <- predict(model_1v, type = "zero")
preds <- as.data.frame(model_1v[c('y','predicted')])

ggplot(preds, aes(x = predicted)) +
  geom_histogram(bins = 30, fill = "lightblue") +
  labs(title = "Распределение структурных нулей",
       x = "Вероятность структурных нулей", y = "Количество") +
  theme_minimal()

ggsave("structural_zeroes.png", dpi = 500, width = 10, height = 6, units = "in")
