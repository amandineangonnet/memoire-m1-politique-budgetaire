# ==============================================================================
# On tente d'exporter directement les tableaux de résultats avec les 3 modèles
# ==============================================================================

# ==============================================================================
#                  MODELE AVEC VARIABLES DE CONTROLE 
# ==============================================================================
#### AGREGATION MAX ####
liste_modeles_110_a = list("Spread" = modele_ols_vtaux_5,
                       "VIX" = modele_ols_vvix_2,
                       "CAC 40" = modele_ols_cac40_2)

matrices_nw_110_a = lapply(liste_modeles_110_a, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f110s = summary(modele_ols_vtaux_5)$fstatistic
p110s = pf(f110s[1], f110s[2], f110s[3], lower.tail = FALSE)
f110v = summary(modele_ols_vvix_2)$fstatistic
p110v = pf(f110v[1], f110v[2], f110v[3], lower.tail = FALSE)

f110c = summary(modele_ols_cac40_2)$fstatistic
p110c = pf(f110c[1], f110c[2], f110c[3], lower.tail = FALSE)

lignes_supp_110_a = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Spread" = c(round(f110s[1], 3), format.pval(p110s, digits = 3)),
  "VIX" = c(round(f110v[1], 3),format.pval(p110v, digits = 3)),
  "CAC 40" = c(round(f110c[1], 3),format.pval(p110c, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)

modelsummary(liste_modeles_110_a, 
             output = "mes_resultats_agreg_vc.tex",
             title = "Impact des chocs politiques sur le spread français",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw_110_a,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_supp_110_a)

#### AGREGATION MED ####
liste_modeles_111_m = list("Spread" = modele_ols_vtaux_d_5,
                           "VIX"= modele_ols_vvix_d_2 ,
                           "CAC 40"= modele_ols_cac40_d_2)

matrices_nw_111_m = lapply(liste_modeles_111_m, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f111s = summary(modele_ols_vtaux_d_5)$fstatistic
p111s = pf(f111s[1], f111s[2], f111s[3], lower.tail = FALSE)
f111v = summary(modele_ols_vvix_d_2)$fstatistic
p111v = pf(f111v[1], f111v[2], f111v[3], lower.tail = FALSE)
f111c = summary(modele_ols_cac40_d_2)$fstatistic
p111c = pf(f111c[1], f111c[2], f111c[3], lower.tail = FALSE)

lignes_supp_111_m = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Spread" = c(round(f111s[1], 3), format.pval(p111s, digits = 3)),
  "VIX" = c(round(f111v[1], 3), format.pval(p111v, digits = 3)),
  "CAC 40" = c(round(f111c[1], 3), format.pval(p111c, digits = 3)),
  check.names = FALSE)

modelsummary(liste_modeles_111_m, 
             output = "mes_resultats_fact_vc.tex",
             title = "Impact des chocs politiques sur le spread français",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw_111_m,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_supp_111_m)

#### AGREGATION INDIV ####
liste_modeles_112_i = list("Spread" = modele_ols_vtaux_i_5,
                           "VIX" = modele_ols_vvix_i_2,
                           "CAC 40" = modele_ols_cac40_i_2)

matrices_nw_112_i = lapply(liste_modeles_112_i, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f112s = summary(modele_ols_vtaux_i_5)$fstatistic
p112s = pf(f112s[1], f112s[2], f112s[3], lower.tail = FALSE)
f112v = summary(modele_ols_vvix_i_2)$fstatistic
p112v = pf(f112v[1], f112v[2], f112v[3], lower.tail = FALSE)
f112c = summary(modele_ols_cac40_i_2)$fstatistic
p112c = pf(f112c[1], f112c[2], f112c[3], lower.tail = FALSE)

lignes_supp_112_i = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Spread" = c(round(f112s[1], 3), format.pval(p112s, digits = 3)),
  "VIX" = c(round(f112v[1], 3), format.pval(p112v, digits = 3)),
  "CAC 40" = c(round(f112c[1], 3), format.pval(p112c, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)

modelsummary(liste_modeles_112_i, 
             output = "mes_resultats_indiv_vc.tex",
             title = "Impact des chocs politiques sur le spread français",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw_112_i,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_supp_112_i)
# ==============================================================================

# ==============================================================================
#                                 MODELE NAIF
# ==============================================================================
#### AGREGATION MAX ####
liste_modeles_101_a = list("Spread" = modele_ols_vtaux_1,
                          "VIX" = modele_ols_vvix_1,
                          "CAC 40" = modele_ols_cac40_1)

matrices_nw_101_a = lapply(liste_modeles_101_a, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f101s = summary(modele_ols_vtaux_1)$fstatistic
p101s = pf(f101s[1], f101s[2], f101s[3], lower.tail = FALSE)
f101v = summary(modele_ols_vvix_1)$fstatistic
p101v = pf(f101v[1], f101v[2], f101v[3], lower.tail = FALSE)
f101c = summary(modele_ols_cac40_1)$fstatistic
p101c = pf(f101c[1], f101c[2], f101c[3], lower.tail = FALSE)

lignes_supp_101_a = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Spread" = c(round(f101s[1], 3), format.pval(p101s, digits = 3)),
  "VIX" = c(round(f101v[1], 3), format.pval(p101v, digits = 3)),
  "CAC 40" = c(round(f101c[1], 3), format.pval(p101c, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)

modelsummary(liste_modeles_101_a, 
             output = "mes_resultats_agreg_n.tex",
             title = "Impact des chocs politiques sur le spread français",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw_101_a,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_supp_101_a)

#### AGREGATION MED ####
liste_modeles_102_m = list("Spread" = modele_ols_vtaux_d_1,
                           "VIX"= modele_ols_vvix_d_1,
                           "CAC 40"= modele_ols_cac40_d_1)

matrices_nw_102_m = lapply(liste_modeles_102_m, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f102s = summary(modele_ols_vtaux_d_1)$fstatistic
p102s = pf(f102s[1], f102s[2], f102s[3], lower.tail = FALSE)
f102v = summary(modele_ols_vvix_d_1)$fstatistic
p102v = pf(f102v[1], f102v[2], f102v[3], lower.tail = FALSE)
f102c = summary(modele_ols_cac40_d_1)$fstatistic
p102c = pf(f102c[1], f102c[2], f102c[3], lower.tail = FALSE)

lignes_supp_102_m = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Spread" = c(round(f102s[1], 3), format.pval(p102s, digits = 3)),
  "VIX" = c(round(f102v[1], 3), format.pval(p102v, digits = 3)),
  "CAC 40" = c(round(f102c[1], 3), format.pval(p102c, digits = 3)),
  check.names = FALSE)

modelsummary(liste_modeles_102_m, 
             output = "mes_resultats_fact_n.tex",
             title = "Impact des chocs politiques sur le spread français",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw_102_m,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_supp_102_m)

#### AGREGATION INDIV ####
liste_modeles_103_i = list("Spread" = modele_ols_vtaux_i_1,
                           "VIX" = modele_ols_vvix_i_1,
                           "CAC 40" = modele_ols_cac40_i_1)

matrices_nw_103_i = lapply(liste_modeles_103_i, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f103s = summary(modele_ols_vtaux_i_1)$fstatistic
p103s = pf(f103s[1], f103s[2], f103s[3], lower.tail = FALSE)
f103v = summary(modele_ols_vvix_i_1)$fstatistic
p103v = pf(f103v[1], f103v[2], f103v[3], lower.tail = FALSE)
f103c = summary(modele_ols_cac40_i_1)$fstatistic
p103c = pf(f103c[1], f103c[2], f103c[3], lower.tail = FALSE)

lignes_supp_103_i = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Spread" = c(round(f103s[1], 3), format.pval(p103s, digits = 3)),
  "VIX" = c(round(f103v[1], 3), format.pval(p103v, digits = 3)),
  "CAC 40" = c(round(f103c[1], 3), format.pval(p103c, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)

modelsummary(liste_modeles_103_i, 
             output = "mes_resultats_indiv_n.tex",
             title = "Impact des chocs politiques sur le spread français",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw_103_i,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_supp_103_i)
# ==============================================================================