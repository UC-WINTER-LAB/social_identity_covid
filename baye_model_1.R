source("cleaning.R")

# Model 1a: political_party -> ingroup -----------------------------------------
priors_1 <- c(
  prior(normal(0, 1), class = "b")
)

m1 <- brm(
  ingroup ~ political_party + age + sex,
  data = analysis_df,
  family = gaussian,
  prior = priors_1,
  chains = 4, cores = 4
)

summary(m1)
bayestestR::rope(m1, range = c(-0.05, 0.05))

# Model 1b: political_beliefs -> ingroup ---------------------------------------
priors_1_beliefs <- c(
  prior(normal(0, 1), class = "b")
)

m1_beliefs <- brm(
  ingroup ~ political_beliefs + age + sex,
  data = analysis_df,
  family = gaussian,
  prior = priors_1_beliefs,
  chains = 4, cores = 4
)

summary(m1_beliefs)
bayestestR::rope(m1_beliefs, range = c(-0.05, 0.05))