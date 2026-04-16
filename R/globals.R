# R/globals.R
# Tell R CMD check that these names are created programmatically (e.g., inside
# data.frame/transform/tibble ops) so it should not warn about
# "no visible binding for global variable".
utils::globalVariables(c(
  # --- existing ---
  "Value", "approx F", "num df", "den df", "p",
  "stat", "estimate", "ci_low", "ci_high",
  "g_low", "g_high", "d_low", "d_high",
  "p2",
  "RD", "RD_low", "RD_high",
  "RR", "RR_low", "RR_high",
  "OR", "OR_low", "OR_high",
  "Term", "Test",

  # --- apa_manova ---
  "Pillai", "Wilks", "Hotelling-Lawley", "Roy",

  # --- apa_ancova / apa_twoway_anova ---
  "Source", "SS", "MS", "emmean", "lower.CL", "upper.CL",
  "SE", "F.ratio", "p.value", "df1", "df2",

  # --- apa_multilevel ---
  "grp", "var1", "vcov", "sdcor",
  "Df", "AIC", "BIC", "logLik", "Chisq", "Chi Df", "Pr(>Chisq)",
  "R2m", "R2c"
))
