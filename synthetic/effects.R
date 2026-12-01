# Planted effects for synthetic runs. Each element is function(data) -> data,
# applied to complete generated values before missingness. Effects act on raw
# input columns, so write them on the scale the pipeline models (pTau-217 is
# logged in preparation: multiply it by exp(effect)). Keep the list empty to
# generate structure only.
synthetic_effects <- list(
  # Example: higher N3% lowers log plasma pTau-217, more strongly with
  # nocturnal hypertension (SBP >= 120 or DBP >= 70).
  # function(data) {
  #   z <- as.numeric(scale(data$psg_n3_per))
  #   nocturnal <- data$BP24h_asleep_sys_mean >= 120 | data$BP24h_asleep_dia_mean >= 70
  #   data[, ptau217_mean_conc_plasma := ptau217_mean_conc_plasma *
  #     exp(-0.10 * z - 0.20 * z * nocturnal)]
  # }
)
