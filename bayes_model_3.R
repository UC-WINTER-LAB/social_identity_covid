source("cleaning.R")
source("fun.R")

# Model 3a: political_party ----------------------------------------------------
m3_act   <- bf(act ~ political_party + age + sex)
m3_proto <- bf(prototypicality ~ political_party + age + sex)
z_model  <- bf(ingroup ~ act + prototypicality + political_party + age + sex)

m3_naive_nz <- brm(
  m3_proto + m3_act + z_model + set_rescor(FALSE),
  data = analysis_df,
  family = gaussian,
  chains = 4, cores = 4
)

priors_ili_3 <- c(
  prior(normal(0, 1), class = "b", resp = "act"),
  prior(normal(0, 1), class = "b", resp = "prototypicality"),
  prior(normal(0, 1), class = "b", resp = "ingroup")
)

m3_informed_nz <- brm(
  m3_act + m3_proto + z_model + set_rescor(FALSE),
  prior = priors_ili_3,
  data = analysis_df,
  family = gaussian,
  sample_prior = "yes",
  chains = 4, cores = 4
)

summary(m3_informed_nz)

post_m3a <- as_draws_df(m3_informed_nz) %>%
  mutate(
    ind3_act   = b_act_political_partyNational * b_ingroup_act,
    ind3_proto = b_prototypicality_political_partyNational * 
      b_ingroup_prototypicality,
    ind3_total = ind3_act + ind3_proto,
    direct     = b_ingroup_political_partyNational,
    total      = direct + ind3_total
  )

bayestestR::rope(
  post_m3a %>%
    dplyr::select(
      b_act_political_partyNational, b_act_age, b_act_sexMale,
      b_prototypicality_political_partyNational, b_prototypicality_age, 
      b_prototypicality_sexMale,
      b_ingroup_act, b_ingroup_prototypicality, b_ingroup_age, b_ingroup_sexMale,
      b_ingroup_political_partyNational
    ),
  range = c(-0.05, 0.05)
)

results_m3a <- post_m3a %>%
  summarise(
    across(
      c(ind3_proto, ind3_act, ind3_total, direct, total),
      list(
        estimate = mean,
        lower_95 = ~quantile(.x, 0.025),
        upper_95 = ~quantile(.x, 0.975)
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("effect", ".value"),
    names_pattern = "(.*)_(estimate|lower_95|upper_95)"
  )

results_m3a

bayestestR::rope(
  post_m3a %>%
    dplyr::select(ind3_proto, ind3_act, ind3_total, direct, total),
  range = c(-0.05, 0.05)
)

agg_draw(m3_informed_nz, m3_naive_nz) %>%
  ggplot(aes(x = vals, color = model)) +
  geom_density() +
  facet_wrap(~var, scales = "free")

# Model 3b: political_beliefs --------------------------------------------------
m3_bel_act   <- bf(act ~ political_beliefs + age + sex)
m3_bel_proto <- bf(prototypicality ~ political_beliefs + age + sex)
z_bel_model  <- bf(ingroup ~ act + prototypicality + political_beliefs + 
                     age + sex)

m3_bel_naive_nz <- brm(
  m3_bel_proto + m3_bel_act + z_bel_model + set_rescor(FALSE),
  data = analysis_df,
  family = gaussian,
  chains = 4, cores = 4
)

priors_bel_3 <- c(
  prior(normal(0, 1), class = "b", resp = "act"),
  prior(normal(0, 1), class = "b", resp = "prototypicality"),
  prior(normal(0, 1), class = "b", resp = "ingroup")
)

m3_bel_informed_nz <- brm(
  m3_bel_act + m3_bel_proto + z_bel_model + set_rescor(FALSE),
  prior = priors_bel_3,
  data = analysis_df,
  family = gaussian,
  sample_prior = "yes",
  chains = 4, cores = 4
)

summary(m3_bel_informed_nz)

post_m3b <- as_draws_df(m3_bel_informed_nz) %>%
  mutate(
    ind3_act   = b_act_political_beliefs * b_ingroup_act,
    ind3_proto = b_prototypicality_political_beliefs * 
      b_ingroup_prototypicality,
    ind3_total = ind3_act + ind3_proto,
    direct     = b_ingroup_political_beliefs,
    total      = direct + ind3_total
  )

bayestestR::rope(
  post_m3b %>%
    dplyr::select(
      b_act_political_beliefs, b_act_age, b_act_sexMale,
      b_prototypicality_political_beliefs, b_prototypicality_age, 
      b_prototypicality_sexMale,
      b_ingroup_act, b_ingroup_prototypicality, b_ingroup_age, 
      b_ingroup_sexMale,
      b_ingroup_political_beliefs
    ),
  range = c(-0.05, 0.05)
)

results_m3b <- post_m3b %>%
  summarise(
    across(
      c(ind3_proto, ind3_act, ind3_total, direct, total),
      list(
        estimate = mean,
        lower_95 = ~quantile(.x, 0.025),
        upper_95 = ~quantile(.x, 0.975)
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("effect", ".value"),
    names_pattern = "(.*)_(estimate|lower_95|upper_95)"
  )

results_m3b

bayestestR::rope(
  post_m3b %>%
    dplyr::select(ind3_proto, ind3_act, ind3_total, direct, total),
  range = c(-0.05, 0.05)
)

agg_draw(m3_bel_informed_nz, m3_bel_naive_nz) %>%
  ggplot(aes(x = vals, color = model)) +
  geom_density() +
  facet_wrap(~var, scales = "free")