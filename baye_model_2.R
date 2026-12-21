source("cleaning.R")
source("fun.R")

# Model 2a: political_party ----------------------------------------------------
m_adv   <- bf(advancement ~ political_party + age + sex)
m_proto <- bf(prototypicality ~ political_party + age + sex)
m_entre <- bf(entrepreneurship ~ political_party + age + sex)
m_imp   <- bf(impresarioship ~ political_party + age + sex)

y_model <- bf(
  ingroup ~ advancement + prototypicality + entrepreneurship +
    impresarioship + political_party + age + sex
)

m2_naive_nz <- brm(
  m_adv + m_proto + m_entre + m_imp + y_model + set_rescor(FALSE),
  data = analysis_df,
  family = gaussian,
  chains = 4, cores = 4
)

priors_ili_nz <- c(
  prior(normal(0, 1), class = "b", resp = "advancement"),
  prior(normal(0, 1), class = "b", resp = "prototypicality"),
  prior(normal(0, 1), class = "b", resp = "entrepreneurship"),
  prior(normal(0, 1), class = "b", resp = "impresarioship"),
  prior(normal(0, 1), class = "b", resp = "ingroup")
)

m2_informed_nz <- brm(
  m_adv + m_proto + m_entre + m_imp + y_model + set_rescor(FALSE),
  prior = priors_ili_nz,
  data = analysis_df,
  family = gaussian,
  sample_prior = "yes",
  chains = 4, cores = 4
)

summary(m2_informed_nz)

post_m2a <- as_draws_df(m2_informed_nz) %>%
  mutate(
    ind_adv   = b_advancement_political_partyNational * 
      b_ingroup_advancement,
    ind_proto = b_prototypicality_political_partyNational * 
      b_ingroup_prototypicality,
    ind_entre = b_entrepreneurship_political_partyNational * 
      b_ingroup_entrepreneurship,
    ind_imp   = b_impresarioship_political_partyNational * 
      b_ingroup_impresarioship,
    ind_total = ind_adv + ind_proto + ind_entre + ind_imp,
    direct    = b_ingroup_political_partyNational,
    total     = direct + ind_total
  )

bayestestR::rope(
  post_m2a %>%
    dplyr::select(starts_with("b_")),
  range = c(-0.05, 0.05)
)

results_m2a <- post_m2a %>%
  summarise(
    across(
      c(ind_adv, ind_proto, ind_entre, ind_imp, ind_total, direct, total),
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

results_m2a

bayestestR::rope(
  post_m2a %>%
    dplyr::select(ind_adv, ind_proto, ind_entre, ind_imp, 
                  ind_total, direct, total),
  range = c(-0.05, 0.05)
)

agg_draw(m2_informed_nz, m2_naive_nz) %>%
  ggplot(aes(x = vals, color = model)) +
  geom_density() +
  facet_wrap(~var, scales = "free")

# Model 2b: political_beliefs --------------------------------------------------
m_adv_beliefs   <- bf(advancement ~ political_beliefs + age + sex)
m_proto_beliefs <- bf(prototypicality ~ political_beliefs + age + sex)
m_entre_beliefs <- bf(entrepreneurship ~ political_beliefs + age + sex)
m_imp_beliefs   <- bf(impresarioship ~ political_beliefs + age + sex)

y_model_beliefs <- bf(
  ingroup ~ advancement + prototypicality + entrepreneurship +
    impresarioship + political_beliefs + age + sex
)

m2_naive_beliefs <- brm(
  m_adv_beliefs + m_proto_beliefs + m_entre_beliefs +
    m_imp_beliefs + y_model_beliefs + set_rescor(FALSE),
  data = analysis_df,
  family = gaussian,
  chains = 4, cores = 4
)

priors_ili_beliefs <- c(
  prior(normal(0, 1), class = "b", resp = "advancement"),
  prior(normal(0, 1), class = "b", resp = "prototypicality"),
  prior(normal(0, 1), class = "b", resp = "entrepreneurship"),
  prior(normal(0, 1), class = "b", resp = "impresarioship"),
  prior(normal(0, 1), class = "b", resp = "ingroup")
)

m2_informed_beliefs <- brm(
  m_adv_beliefs + m_proto_beliefs + m_entre_beliefs +
    m_imp_beliefs + y_model_beliefs + set_rescor(FALSE),
  prior = priors_ili_beliefs,
  data = analysis_df,
  family = gaussian,
  sample_prior = "yes",
  chains = 4, cores = 4
)

summary(m2_informed_beliefs)

post_m2b <- as_draws_df(m2_informed_beliefs) %>%
  mutate(
    ind_adv   = b_advancement_political_beliefs * 
      b_ingroup_advancement,
    ind_proto = b_prototypicality_political_beliefs * 
      b_ingroup_prototypicality,
    ind_entre = b_entrepreneurship_political_beliefs * 
      b_ingroup_entrepreneurship,
    ind_imp   = b_impresarioship_political_beliefs * 
      b_ingroup_impresarioship,
    ind_total = ind_adv + ind_proto + ind_entre + ind_imp,
    direct    = b_ingroup_political_beliefs,
    total     = direct + ind_total
  )

results_m2b <- post_m2b %>%
  summarise(
    across(
      c(ind_adv, ind_proto, ind_entre, ind_imp, ind_total, direct, total),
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

results_m2b

bayestestR::rope(
  post_m2b %>%
    dplyr::select(ind_adv, ind_proto, ind_entre, ind_imp, 
                  ind_total, direct, total),
  range = c(-0.05, 0.05)
)

agg_draw(m2_informed_beliefs, m2_naive_beliefs) %>%
  ggplot(aes(x = vals, color = model)) +
  geom_density() +
  facet_wrap(~var, scales = "free")
