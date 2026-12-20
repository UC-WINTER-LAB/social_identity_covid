
source("cleaning.R")
source("fun.R")

# MODEL 4: Direct effects (without mediators)


# lavaan requires numeric/dummy coding for factors (unlike brms)
analysis_sem_df <- analysis_df %>%
  dplyr::mutate(
    political_party_num = dplyr::if_else(political_party == "National", 1, 0),
    sex_num             = dplyr::if_else(sex == "Male", 1, 0)
  )

direct_model <- '
  ingroup ~ c1 * political_party_num + c2 * political_beliefs + age + sex_num
'

fit_direct <- lavaan::sem(direct_model, data = analysis_sem_df)
summary(fit_direct, standardized = TRUE, rsquare = TRUE)

m_direct <- bf(ingroup ~ political_party + political_beliefs + age + sex)

fit_direct_brms <- brm(
  formula = m_direct,
  data = analysis_df,
  family = gaussian,
  chains = 4,
  cores = 4
)

summary(fit_direct_brms)


# ==============================================================================
# MODEL 4: Political party & political beliefs on ACT, proto, and ingroup
# ==============================================================================

# Reference SEM specification (aligned to cleaned lowercase column names)
act_part_orie_model <- '
  # mediators
  prototypicality ~ a1 * political_party + a3 * political_beliefs + age + sex
  act             ~ a2 * political_party + a4 * political_beliefs + age + sex
  ingroup         ~ b1 * prototypicality + b2 * act

  # direct effect
  ingroup ~ c1 * political_party + c2 * political_beliefs + age + sex

  # indirect effects
  ind_proto_part := a1 * b1
  ind_act_part   := a2 * b2
  ind_proto_orie := a3 * b1
  ind_act_orie   := a4 * b2

  # total effects
  total1 := ind_proto_part + ind_act_part + c1
  total2 := ind_proto_orie + ind_act_orie + c2
'

m4_act <- bf(act ~ political_party + political_beliefs + age + sex)
m4_proto <- bf(prototypicality ~ political_party + political_beliefs + age + sex)
x_model <- bf(
  ingroup ~ act + prototypicality +
    political_party + political_beliefs + age + sex
)

m4_naive_nz <- brm(
  m4_act + m4_proto + x_model + set_rescor(FALSE),
  data = analysis_df,
  family = gaussian,
  chains = 4,
  cores = 4
)

priors_m4 <- c(
  prior(normal(0, 1), class = "b", resp = "act"),
  prior(normal(0, 1), class = "b", resp = "prototypicality"),
  prior(normal(0, 1), class = "b", resp = "ingroup")
)

m4_informed_nz <- brm(
  m4_act + m4_proto + x_model + set_rescor(FALSE),
  prior = priors_m4,
  data = analysis_df,
  family = gaussian,
  sample_prior = "yes",
  chains = 4,
  cores = 4
)

summary(m4_informed_nz)

post_m4_raw <- as_draws_df(m4_informed_nz)
bayestestR::rope(
  post_m4_raw %>%
    dplyr::select(
      b_act_political_partyNational,
      b_act_political_beliefs,
      b_act_age,
      b_act_sexMale,
      
      b_prototypicality_political_partyNational,
      b_prototypicality_political_beliefs,
      b_prototypicality_age,
      b_prototypicality_sexMale,
      
      b_ingroup_act,
      b_ingroup_prototypicality,
      b_ingroup_age,
      b_ingroup_sexMale,
      b_ingroup_political_partyNational,
      b_ingroup_political_beliefs
    ),
  range = c(-0.05, 0.05)
)

# Model 4 - indirect / total effects -------------------------------------------
post_m4 <- as_draws_df(m4_informed_nz) %>%
  dplyr::mutate(
    # Political party indirect effects
    ind_act_part   = b_act_political_partyNational * b_ingroup_act,
    ind_proto_part = b_prototypicality_political_partyNational * b_ingroup_prototypicality,
    ind_total_part = ind_act_part + ind_proto_part,
    
    # Political beliefs indirect effects
    ind_act_orie   = b_act_political_beliefs * b_ingroup_act,
    ind_proto_orie = b_prototypicality_political_beliefs * b_ingroup_prototypicality,
    ind_total_orie = ind_act_orie + ind_proto_orie,
    
    # Direct effects
    direct_part = b_ingroup_political_partyNational,
    direct_orie = b_ingroup_political_beliefs,
    
    # Total effects
    total_part = direct_part + ind_total_part,
    total_orie = direct_orie + ind_total_orie
  )

post_m4 %>%
  dplyr::summarise(
    across(
      c(
        ind_act_part, ind_proto_part, ind_total_part,
        ind_act_orie, ind_proto_orie, ind_total_orie,
        direct_part, direct_orie, total_part, total_orie
      ),
      list(
        estimate = mean,
        lower_95 = ~quantile(.x, 0.025),
        upper_95 = ~quantile(.x, 0.975)
      )
    )
  )

results_4 <- post_m4 %>%
  dplyr::summarise(
    across(
      c(
        ind_act_part, ind_proto_part, ind_total_part,
        ind_act_orie, ind_proto_orie, ind_total_orie,
        direct_part, direct_orie, total_part, total_orie
      ),
      list(
        estimate = mean,
        lower_95 = ~quantile(.x, 0.025),
        upper_95 = ~quantile(.x, 0.975)
      )
    )
  ) %>%
  tidyr::pivot_longer(
    everything(),
    names_to = c("effect", ".value"),
    names_pattern = "(.*)_(estimate|lower_95|upper_95)"
  )

results_4

bayestestR::rope(
  post_m4 %>%
    dplyr::select(
      ind_act_part, ind_proto_part, ind_total_part,
      ind_act_orie, ind_proto_orie, ind_total_orie,
      direct_part, direct_orie,
      total_part, total_orie
    ),
  range = c(-0.05, 0.05)
)

# Model 4 posterior density comparison -----------------------------------------
agg_draw(m4_informed_nz, m4_naive_nz) %>%
  ggplot(aes(x = vals, color = model)) +
  geom_density() +
  facet_wrap(~var, scales = "free")