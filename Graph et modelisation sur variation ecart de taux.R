# ============================================================================ #
# Ce document étudie l'impact des chocs/annonces sur la variation de l'écart de  
# taux français et allemand sur un horizon 10 ans.
# Cette série est stationnaire et ainsi éclipse le risque de régression 
# fallacieuse. 
# ============================================================================ #

############################### BIBLIOTHEQUES ##################################
library(readxl) # lire les fichiers excel
library(dplyr)  #L'opérateur "pipe" %>%, fonctions "mutate", "filter"...
library(tidyquant) # données financières
library(ggfortify) # package "autoplot"
library(ggplot2) # graphiques jolies
library(tseries) # test de Phillips-Perron, test KPSS, Test de Jarque-Bera
library(urca) # test de ADF
library(forecast) # ggAcf, ggPacf
library(gridExtra) # poser ensemble les graphiques (dans ce code ggAcf, ggPacf)
library(broom) # Tableaux des résultats pour ARIMA
library(lmtest) # test de DW
library(FinTS) # test ARCH
library(rugarch) # Garch model
library(tidyverse)
library(zoo)
library(sandwich)
library(modelsummary)
library(whitestrap)
library(stargazer)
library(modelsummary)
################################################################################

############################ ESPACE DE TRAVAIL #################################
setwd("C:/Users/amand/OneDrive/Documents/Master QAE/M1 QAE/Stage/Annonces de politiques macroéconomiques et contenu informationnel/Base_de_donnees")
################################################################################

###################### IMPORTATION DE LA BDD ###################################
df = read_csv2("bdd_totale.csv") #base de données totale

df$annonce_facteur = as.factor(df$annonces_budg)
df$annonce_facteur = relevel(df$annonce_facteur, ref = "0")
################################################################################

########################### CONVERSION EN FORMAT TS ############################
df_ts = xts(df[, c("clot_cac40", "ouv_cac40",
                   "log_ret_cac40", "varia_cac40_t", "clot_btp",
                   "ouv_btp", "ecart_taux_clot_btp",            
                   "ecart_taux_ouv_btp", "varia_ecart_clot_btp_t",         
                   "varia_ecart_clot__btp_t_moins_1", "varia_ecart_ouv_btp_clot",       
                   "ouv_tbonds", "clot_tbonds",                    
                   "varia_t_bonds_clot", "varia_t_bonds_ouv",             
                   "varia_t_bonds_tmoins1", "clot_tsr",                       
                   "ouv_tsr","varia_tsr_clot",                 
                   "varia_tsr_ouv", "varia_tsr_ouv_clot",
                   "clot_oat", "ouv_oat", "clot_bund",
                   "ouv_bund", "ecart_taux_clot","ecart_taux_ouv",
                   "log_ecart_taux", "varia_ecart_clot_t",  
                   "varia_ecart_clot_t_moins_1",
                   "varia_ecart_ouv_clot", "clot_vix",
                   "ouv_vix", "log_ret_vix", "varia_vix_t",
                   "varia_vix_t_moins_1","taux_ope_refi",
                   "varia_taux_refi_t", "varia_taux_refi_t_moins_1",
                   "clot_petrole", "ouv_petrole", "log_ret_petrole",           
                   "varia_petrole_t", "varia_petrole_t_moins_1",   
                   "clot_eurusd", "ouv_eurusd", "log_ret_eurusd",
                   "varia_eurusd_t", "varia_eurusd_t_moins_1",
                   "clot_sp500", "ouv_sp500", "log_ret_sp500",
                   "varia_sp500_t", "varia_sp500_t_moins_1",
                   "clot_eurostoxx", "ouv_eurostoxx",
                   "log_ret_eurostoxx", "varia_eurostoxx_t",
                   "varia_eurostoxx_t_moins_1", "indicateur_climat",
                   "varia_climat", "indice_ipc", "varia_ipc",
                   "indicateur_retourn", "varia_retourn",
                   "annonces_budg", "chocs_politiques", "dp_2",
                   "plfr_2_2020", "plfr_3_2020",
                   "cm_19_pr", "plf_2021", "plfr_4_2020",
                   "plfr_1_2021", "plfr_2_2021", "plf_2022",
                   "dp_12", "plfr_1_2022", "plfr_2_2022", "plf_2023",
                   "plf_2024", "plf_2025", "plf_2026", "motion_retraite",
                   "dissolution", "deficit_excessif", "chute_barnier",
                   "chute_bayrou", "demission_lecornu", 
                   "annonce_facteur", "d_covid", "mesure_hebdo", 
                   "var_covid",
                   "indice_incertitude", "varia_baker", 
                   "indice_sovciss", "varia_sovciss" , 
                   "indice_scotti_incertitude", "varia_scotti_incertitude",
                   "indice_scotti_surprise", "varia_scotti_surprise",
                   "déficit_.PIB", "déficit_Md.", "dette_.PIB", "dette_Md.",
                   "annonces_global")],
            order.by = as.Date(df$date))
head(df_ts)
################################################################################

# ============ STATISTIQUES DESCRIPTIVES ET GRAPHIQUES =========================
summary(df$ecart_taux_clot)
summary(df$varia_ecart_clot_t)
#### PREPARATION DES DONNES ####
df_ts_sans_we = df_ts[.indexwday(df_ts) != 0 & .indexwday(df_ts) != 6]
df_plot = data.frame(
  date = index(df_ts_sans_we),
  varia_ecart_taux = as.numeric(coredata(df_ts_sans_we)[, "varia_ecart_clot_t"]),
  ecart_taux = as.numeric(coredata(df_ts_sans_we)[, "ecart_taux_clot"]),
  annonces = coredata(df_ts_sans_we)[, "annonces_global"],
  chocs_politiques = coredata((df_ts_sans_we)[, "chocs_politiques"]),
  clot_oat = as.numeric(coredata((df_ts_sans_we)[,"clot_oat"])),
  clot_bund = as.numeric(coredata((df_ts_sans_we)[,"clot_bund"]))
)
dates_annonces = df_plot$date[df_plot$annonces == 1]
dates_chocs = df_plot$date[df_plot$chocs_politiques == 1]

df_plot = df_plot %>%
  drop_na()

#### GRAPHIQUE SUR VAR ECART TAUX ####
var_ecart_taux_plot = ggplot(df_plot, aes(x = date, y = varia_ecart_taux)) +
  geom_line(color = "gray25",
            linewidth = 0.6) +
  geom_vline(data = subset(df_plot, annonces ==1),
             aes(xintercept = date, linetype = "Annonces budgétaires"),
             color = "black", 
             linewidth = 0.5,
             key_glyph = "path") +
  geom_vline(data = subset(df_plot, chocs_politiques ==1),
             aes(xintercept = date, linetype = "Chocs politiques"),
             color = "black", 
             linewidth = 0.5,
             key_glyph = "path") +  
  scale_linetype_manual(name = "Type d'événements",
                        values = c("Annonces budgétaires" = "dotted", "Chocs politiques" = "longdash"),
                        guide = guide_legend(direction = "vertical",     # Force les éléments à s'empiler verticalement
                                             ncol = 1,                   # Tout sur une seule colonne (l'un au-dessus de l'autre)
                                             title.position = "top",     # Place le titre "Type d'événement" proprement au-dessus
                                             label.position = "right"    # Texte à droite des symboles
                                             )) +
  coord_cartesian(xlim = c(as.Date("2020-03-01"), as.Date("2026-02-01"))) +
  theme_minimal() +
  theme(axis.title.y = element_text(size = 9),
        legend.position = c(0.22, 0.13),      # Replacé bien à droite (0.85) et un poil plus haut (0.15)
        legend.direction = "vertical", 
        legend.box = "vertical",
        legend.key.width = unit(1.2, "cm"),   # Largeur des tirets pour bien les distinguer
        legend.title = element_text(size = 9, face = "bold"), 
        legend.text = element_text(size = 9),
        legend.background = element_rect(fill = "white", color = "grey80"),
        legend.margin = margin(4, 4, 4, 4))+
  labs(x = NULL, 
       y = "Variation de l'écart de taux (en points de pourcentage)")

var_ecart_taux_plot

#### GRAPHIQUE SUR ECART TAUX ####
ecart_taux_plot = ggplot(df_plot, aes(x = date, y = ecart_taux)) +
  geom_line(color = "gray25",
            linewidth = 0.6) +
  geom_vline(data = subset(df_plot, annonces ==1),
             aes(xintercept = date, linetype = "Annonces budgétaires"),
             color = "black", 
             linewidth = 0.5,
             key_glyph = "path") +
  geom_vline(data = subset(df_plot, chocs_politiques ==1),
             aes(xintercept = date, linetype = "Chocs politiques"),
             color = "black", 
             linewidth = 0.5,
             key_glyph = "path") +  
  scale_linetype_manual(name = "Type d'événements",
                        values = c("Annonces budgétaires" = "dotted", "Chocs politiques" = "longdash"),
                        guide = guide_legend(direction = "vertical",     # Force les éléments à s'empiler verticalement
                                             ncol = 1,                   # Tout sur une seule colonne (l'un au-dessus de l'autre)
                                             title.position = "top",     # Place le titre "Type d'événement" proprement au-dessus
                                             label.position = "right")) +    # Texte à droite des symboles
  coord_cartesian(xlim = c(as.Date("2020-03-01"), as.Date("2026-02-01"))) +
  theme_minimal() +
  theme(axis.title.y = element_text(size = 9),
        legend.position = c(0.22, 0.85),      # Replacé bien à droite (0.85) et un poil plus haut (0.15)
        legend.direction = "vertical", 
        legend.box = "vertical",
        legend.key.width = unit(1.2, "cm"),   # Largeur des tirets pour bien les distinguer
        legend.title = element_text(size = 9, face = "bold"), 
        legend.text = element_text(size = 9),
        legend.background = element_rect(fill = "white", color = "grey80"),
        legend.margin = margin(4, 4, 4, 4))+
  labs(x = NULL, 
       y = "Ecart de taux")

ecart_taux_plot

#### GRAPHIQUE COMPARATIF DU TAUX OAT ET BUND ####
oat_bund_plot = ggplot(df_plot, aes(x=date))+
  geom_line(aes(y = clot_oat, linetype = "Cloture OAT"), color ="grey25", linewidth = 1) +
  geom_point(aes(y = clot_oat, shape = "Cloture OAT"), color ="grey25", size = 2) +
  geom_line(aes(y = clot_bund, linetype = "Cloture BUND"), linewidth = 1) +
  geom_point(aes(y =clot_bund, shape = "Cloture BUND"), size = 2) +
  scale_linetype_manual(values = c("Cloture OAT" = "solid", "Cloture BUND" = "solid"),
                        breaks = c("Cloture OAT", "Cloture BUND")) +
  scale_shape_manual(values = c("Cloture OAT" = 16, "Cloture BUND" = 17),
                     breaks = c("Cloture OAT", "Cloture BUND")) +
  labs(x = "Période",
       y = "Taux en %",
       shape = "Taux associés aux titres \nde dette souveraine",    
       linetype = "Taux associés aux titres \nde dette souveraine") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", hjust = 0.5), # Titre centré et en gras
        legend.position = c(0.8, 0.2),
        legend.background = element_rect(fill = "white", color = "grey80"),
        legend.margin = margin(4, 4, 4, 4)) 

oat_bund_plot
#===============================================================================

#===============================================================================
### 2. MODELE CHOCS POLITIQUES et VAR° ECART DE TAUX & CO ####

#### ============== AUCUNE VARIABLE DE CONTROLE =========================== ####
########### BOF REGRESSION ENSEMBLE CHOC ET ANNONCES ECART TAUX ################
####### OKAY : MODELE OLS var°ecart taux sans variables de contrôles ########
modele_ols_vtaux_1 = lm(varia_ecart_clot_t ~ annonces_global + chocs_politiques, 
                       data = df)
summary(modele_ols_vtaux_1)

####### !! TEST SUR LES RESIDUS !! ######
#AUTOCORRELATION
bgtest(modele_ols_vtaux_1, order = 1) #autocorrélation = correction HAC
bgtest(modele_ols_vtaux_1, order = 5) #autocorrélation d'ordre 5
dwtest(modele_ols_vtaux_1) #autocorrelation
Box.test(residuals(modele_ols_vtaux_1), type="Ljung-Box") #autocorrélation

#HETEROSCEDASTICITE
bptest(modele_ols_vtaux_1) #homoscédasticité = pas correction de White
Box.test(residuals(modele_ols_vtaux_1)^2, type="Ljung-Box") #heteroscédasticité

#NORMALITE
jarque.bera.test(residuals(modele_ols_vtaux_1)) #non normal mais TCL

#adf.test(residuals(modele_ols_taux_1)) #stationnarité

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vtaux_1 = coeftest(modele_ols_vtaux_1, 
                                     vcov = NeweyWest(modele_ols_vtaux_1,
                                                      prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vtaux_1)
################################################################################
# Ce modèle ne comporte pas de coefficient significatif, 
# Fisher rejette la significativité globale du modèle

########### BOF REGRESSION ENSEMBLE CHOC ET ANNONCES 1 -1 0 ECART TAUX ################
####### MODELE OLS var°ecart taux sans variables de contrôles ########
modele_ols_vtaux_d_1 = lm(varia_ecart_clot_t ~ annonce_facteur + chocs_politiques, 
                        data = df)
summary(modele_ols_vtaux_d_1)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vtaux_d_1 = coeftest(modele_ols_vtaux_d_1, 
                                      vcov = NeweyWest(modele_ols_vtaux_d_1,
                                                       prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vtaux_d_1)
################################################################################
# Ce modèle comporte un coefficient significatif sur les annonces restrictives
# Fisher rejette la significativté globale du modèle

############ PROBLEME REGRESSION INDIV CHOC ET ANNONCES #############################
#######  MODELE OLS var°ecart taux sans variables de contrôles ###########
modele_ols_vtaux_i_1 = lm(varia_ecart_clot_t ~ demission_lecornu + motion_retraite + 
                           chute_barnier + chute_bayrou + dissolution + 
                           deficit_excessif + dp_2 + plfr_2_2020 + 
                           cm_19_pr + plfr_4_2020 + plf_2021 + plfr_3_2020 + 
                           plfr_1_2021 + plfr_2_2021 + plf_2022 + dp_12 +
                           plfr_1_2022 + plfr_2_2022 + plf_2023 + 
                           plf_2024 + plf_2025+ plf_2026, 
                         data = df)
summary(modele_ols_vtaux_i_1)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vtaux_i_1 = coeftest(modele_ols_vtaux_i_1, 
                                       vcov = NeweyWest(modele_ols_vtaux_i_1,
                                                        prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vtaux_i_1)
################################################################################
# Ce modèle comporte des coefficients significatifs 
# Fisher ne rejette pas la significativité globale du modèle


#===================== 5. AVEC VARIABLES DE CONTROLES ============================
###########  REGRESSION ENSEMBLE CHOC ET ANNONCES ECART TAUX ################
####### OKAY : MODELE OLS var°ecart taux avec VC ########
modele_ols_vtaux_5 = lm(varia_ecart_clot_t ~ annonces_global + chocs_politiques +
                          varia_vix_t + varia_tsr_clot +
                          varia_t_bonds_tmoins1 + mesure_hebdo + indice_sovciss, 
                       data = df)
summary(modele_ols_vtaux_5)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vtaux_5 = coeftest(modele_ols_vtaux_5, 
                                     vcov = NeweyWest(modele_ols_vtaux_5,
                                                      prewhite = FALSE))

# On affiche le résultat
print(resultats_robustes_vtaux_5)
# On prenant ces résultats, une politique restrictive augmente l'écart de taux ?
################################################################################
# Ce modèle ne comporte pas de coefficient significatif sur les variables d'intérêts, 
# et est significatif au seuil de 1 %

############ OK REGRESSION ENSEMBLE CHOC ET ANNONCES ECART TAUX ###############
####### OKAY : MODELE OLS var°ecart taux avec varia_vix_t, taux sans risque, var_t-1 du taux américain à 2 ans ########
modele_ols_vtaux_d_5 = lm(varia_ecart_clot_t ~ annonce_facteur + chocs_politiques +
                          varia_vix_t + mesure_hebdo + varia_tsr_clot +
                          varia_t_bonds_tmoins1 + indice_sovciss, 
                        data = df)
summary(modele_ols_vtaux_d_5)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vtaux_d_5 = coeftest(modele_ols_vtaux_d_5, 
                                      vcov = NeweyWest(modele_ols_vtaux_d_5,
                                                       prewhite = FALSE))

# On affiche le résultat
print(resultats_robustes_vtaux_d_5)
################################################################################
# Ce modèle comporte un coefficient significatif sur les annonces restrictives
# et est significatif globalement

############ OK REGRESSION INDIV CHOC ET ANNONCES #################################
####### MODELE OLS var°ecart taux avec varia_vix_t, taux sans risque, var_t-1 du taux américain à 2 ans ###########
modele_ols_vtaux_i_5 = lm(varia_ecart_clot_t ~ demission_lecornu + motion_retraite + 
                            chute_barnier + chute_bayrou + dissolution + 
                            deficit_excessif + dp_2 + plfr_2_2020 + 
                            cm_19_pr + plfr_4_2020 + plf_2021 + plfr_3_2020 + 
                            plfr_1_2021 + plfr_2_2021 + plf_2022 + dp_12 +
                            plfr_1_2022 + plfr_2_2022 + plf_2023 + 
                            plf_2024 + plf_2025+ plf_2026 +
                            varia_vix_t + mesure_hebdo + varia_tsr_clot +
                            varia_t_bonds_tmoins1 + indice_sovciss, 
                          data = df)
summary(modele_ols_vtaux_i_5)
####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vtaux_i_5 = coeftest(modele_ols_vtaux_i_5, 
                                                 vcov = NeweyWest(modele_ols_vtaux_i_5,
                                                                  prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vtaux_i_5)
################################################################################
# Ce modèle comporte des coefficients significatifs et
# Fisher donne un modèle globalement significatif


#### ============== 2. VARIABLE DE CONTROLE MAXIMUM =========================== ####
########### REGRESSION ENSEMBLE CHOC ET ANNONCES ECART TAUX ################
####### OKAY : MODELE OLS var°ecart taux Global #####
modele_ols_vtaux_2 = lm(varia_ecart_clot_t ~ annonces_global + chocs_politiques +
                          mesure_hebdo + varia_tsr_clot + varia_vix_t +
                          varia_petrole_t + varia_t_bonds_tmoins1 + 
                          varia_eurusd_t + 
                          indicateur_climat + indice_ipc + indicateur_retourn +
                          indice_sovciss +
                          indice_scotti_incertitude + dette_Md., 
                        data = df)
summary(modele_ols_vtaux_2)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vtaux_2 = coeftest(modele_ols_vtaux_2, 
                                      vcov = NeweyWest(modele_ols_vtaux_2,
                                                       prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vtaux_2)
################################################################################
# Ce modèle ne comporte pas de coefficient significatif sur les variables d'intérêts, 
# Fisher donne un significativité globale au modèle

########### BOF REGRESSION ENSEMBLE CHOC ET ANNONCES 1 -1 0 ECART TAUX ################
####### OKAY : MODELE OLS var°ecart taux ########
modele_ols_vtaux_d_2 = lm(varia_ecart_clot_t ~ annonce_facteur + chocs_politiques +
                            mesure_hebdo + varia_tsr_clot + varia_vix_t +
                            varia_petrole_t + varia_t_bonds_tmoins1 + 
                            varia_eurusd_t + 
                            indicateur_climat + indice_ipc + indicateur_retourn +
                            indice_sovciss +
                            indice_scotti_incertitude + dette_Md., 
                          data = df)
summary(modele_ols_vtaux_d_2)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vtaux_d_2 = coeftest(modele_ols_vtaux_d_2, 
                                        vcov = NeweyWest(modele_ols_vtaux_d_2,
                                                         prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vtaux_d_2)
################################################################################
# Ce modèle comporte un coefficient significatif sur les annonces restrictives
# Fisher donne une significativité globale au modèle

############ PROBLEME REGRESSION INDIV CHOC ET ANNONCES #############################
####### OKAY : MODELE OLS var°ecart taux ###########
modele_ols_vtaux_i_2 = lm(varia_ecart_clot_t ~ demission_lecornu + motion_retraite + 
                            chute_barnier + chute_bayrou + dissolution + 
                            deficit_excessif + dp_2 + plfr_2_2020 + 
                            cm_19_pr + plfr_4_2020 + plf_2021 + plfr_3_2020 + 
                            plfr_1_2021 + plfr_2_2021 + plf_2022 + dp_12 +
                            plfr_1_2022 + plfr_2_2022 + plf_2023 + 
                            plf_2024 + plf_2025 + plf_2026 + 
                            mesure_hebdo + varia_tsr_clot + varia_vix_t +
                            varia_petrole_t + varia_t_bonds_tmoins1 + 
                            varia_eurusd_t + 
                            indicateur_climat + indice_ipc + indicateur_retourn +
                            indice_sovciss +
                            indice_scotti_incertitude + dette_Md., 
                          data = df)
summary(modele_ols_vtaux_i_2)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vtaux_i_2 = coeftest(modele_ols_vtaux_i_2, 
                                        vcov = NeweyWest(modele_ols_vtaux_i_2,
                                                         prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vtaux_i_2)
################################################################################
# Ce modèle comporte des coefficients significatifs 
# Fisher donne une significativité globale

#===============================================================================
#### EXPORTATION DES RESULTATS AGREGEES  ####
liste_modeles_2 = list("Modèle naïf" = modele_ols_vtaux_1,
                       "Modèle avec contrôle" = modele_ols_vtaux_5)

matrices_nw = lapply(liste_modeles_2, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f1 = summary(modele_ols_vtaux_1)$fstatistic
p1 = pf(f1[1], f1[2], f1[3], lower.tail = FALSE)

f5 = summary(modele_ols_vtaux_5)$fstatistic
p5 = pf(f5[1], f5[2], f5[3], lower.tail = FALSE)

lignes_supp = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Modèle naïf" = c(round(f1[1], 3), format.pval(p1, digits = 3)),
  "Modèle avec contrôle" = c(round(f5[1], 3), format.pval(p5, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)

modelsummary(liste_modeles_2, 
             output = "mes_resultats_agreg_taux.tex",
             title = "Impact des chocs politiques sur le spread français",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_supp)

#### EXPORTATION DES RESULTATS FACTORISES (-1/0/1)  ####
liste_modeles_3 = list("Modèle naïf" = modele_ols_vtaux_d_1,
                       "Modèle avec contrôle" = modele_ols_vtaux_d_5)

matrices_nw = lapply(liste_modeles_3, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f1d = summary(modele_ols_vtaux_d_1)$fstatistic
p1d = pf(f1d[1], f1d[2], f1d[3], lower.tail = FALSE)

f5d = summary(modele_ols_vtaux_d_5)$fstatistic
p5d = pf(f5d[1], f5d[2], f5d[3], lower.tail = FALSE)

lignes_suppd = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Modèle naïf" = c(round(f1d[1], 3), format.pval(p1d, digits = 3)),
  "Modèle avec contrôle" = c(round(f5d[1], 3), format.pval(p5d, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)

modelsummary(liste_modeles_3, 
             output = "mes_resultats_fact_taux.tex",
             title = "Impact des chocs politiques sur le spread français",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_suppd)

#### EXPORTATION DES RESULTATS INDIV  ####
liste_modeles = list("Modèle naïf" = modele_ols_vtaux_i_1,
                     "Modèle avec contrôle" = modele_ols_vtaux_i_5)

matrices_nw = lapply(liste_modeles, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f1i = summary(modele_ols_vtaux_i_1)$fstatistic
p1i = pf(f1i[1], f1i[2], f1i[3], lower.tail = FALSE)

f5i = summary(modele_ols_vtaux_i_5)$fstatistic
p5i = pf(f5i[1], f5i[2], f5i[3], lower.tail = FALSE)

lignes_suppi = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Modèle naïf" = c(round(f1i[1], 3), format.pval(p1i, digits = 3)),
  "Modèle avec contrôle" = c(round(f5i[1], 3), format.pval(p5i, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)


modelsummary(liste_modeles, 
             output = "mes_resultats_indiv_taux.tex",
             title = "Impact des chocs politiques sur le spread français",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_suppi)
#===============================================================================

#===============================================================================
#### EXPORTATION DES STATISTIQUES DESCRIPTIVES ####
datasummary(ecart_taux_clot + clot_oat + clot_bund + varia_ecart_clot_t ~ 
              N + Mean + SD + P25 + Median + P75 + Min + Max,
            data = df,
            output = "stats_desc_taux.tex")
#===============================================================================

#===============================================================================
#### EXPORTATION GRAPHIQUE VARIATION DE L'ECART DE TAUX ####
ggsave(
  filename = "graphique_variation_spread.pdf", 
  plot = var_ecart_taux_plot,
  width = 7,       # Largeur en pouces
  height = 4.5,     # Hauteur en pouces
  device = "pdf"
)

#### EXPORTATION GRAPHIQUE ECART DE TAUX ####
ggsave("graphique_spread.pdf", 
       plot = ecart_taux_plot, 
       width = 8, 
       height = 5, 
       device = "pdf")


#### EXPORTATION GRAPHIQUE OAT ET BUND ####
ggsave("graphique_oat_bund.pdf",
       plot = oat_bund_plot, 
       width = 8, 
       height = 5, 
       device = "pdf")

#===============================================================================
