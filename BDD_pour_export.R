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
library(lubridate)
################################################################################

############################ ESPACE DE TRAVAIL #################################
setwd("C:/Users/amand/OneDrive/Documents/Master QAE/M1 QAE/Stage/Annonces de politiques macroéconomiques et contenu informationnel/Base_de_donnees")
################################################################################

######################### IMPORTATION DES DONNEES ##############################
petrole = read_tsv("BRENTCRUDEOIL_07052026.txt") #prix du baril
cac40 = read_tsv("CAC40_07052026.txt") #cours du cac40
vix = read_tsv("CBOEVIXINDEX_07052026.txt") #cours du vix
climat_affaires = read_csv2("Climat_des_Affaires_13052026.csv") #indice de climat des affaires
bund_10 = read_tsv("DEUBENCHMARK10A_07052026.txt") #taux du bund à 10 ans
eur_usd = read_tsv("EURUSDSPOT_07052026.txt") #taux de change EUR-USD
oat_10 = read_tsv("FRABENCHMARK10A_07052026.txt") #taux des OAT à 10 ans
ipc = read_csv2("IPC_13052026.csv") #indice des prix à la consommation
retourn_conjonct = read_csv2("RETOURNEMENT_CONJONCTURE_13052026.csv") #indice de retournement de conjoncture
sp500 = read_tsv("SP500INDEX_07052026.txt") #cours du s&p 500
taux_refi = read_csv("TAUXOPEREFI_19052026.csv") #taux des opérations principales de refinancement à la BCE
eurostoxx = read_tsv("EUROSTOXX50_19052026.txt") #cours de l'eurostoxx
taux_sans_risque = read_csv("EURIRS10Y.csv") #taux du swap à 10 ans
t_bonds_2 = read_tsv("USABENCHMARK2A_2026-06-02.txt") #taux des bons du trésor américain à 2 ans
btp_10 = read_tsv("ITABENCHMARK10A_2026-06-02.txt") #taux des obligations italiennes à 10 ans
covid_19_prop = read_csv("daily-new-confirmed-covid-19-cases-per-million-people.csv")
indice_incertitude_baker = read_csv2("indice_incertitude_baker.csv")
sovciss_incertitude = read_csv("sovciss_incertitude.csv")
indice_incertitude_scotti = read.csv2("indice_incertitude_scotti.csv")
indice_surprise_scotti = read.csv2("indice_surprise_scotti.csv")
dette_deficit = read.csv2("dette_deficit_INSEE.csv")
################################################################################


############### CONSTITUTION DE LA BASE DE DONNEES FINANCIERE ##################
#Permet d'avoir des données clean, à voir en fonction de ce que je dois utiliser
########## OK BUND 10 ANS ##############
bund_10_exp = bund_10 %>%
  rename(date=date, #On renomme les colonnes en fonction du df auquel elles appartiennent
         ouv_bund=ouv,
         haut_bund=haut,
         bas_bund=bas,
         clot_bund=clot,
         vol_bund=vol,
         devise_bund=devise) %>%
  select(-c(...8, devise_bund, vol_bund)) %>% #on supprime les colonnes que l'on sait inutile
  mutate(date = as_date(dmy_hm(date))) %>% #pour uniformiser les formats de dates
  select(date, clot_bund, ouv_bund)
########## OK OAT 10 ANS ################
oat_10_exp = oat_10 %>%
  rename(date=date,
         ouv_oat=ouv,
         haut_oat=haut,
         bas_oat=bas,
         clot_oat=clot,
         vol_oat=vol,
         devise_oat=devise)%>%
  select(-c(...8, devise_oat, vol_oat))%>%
  mutate(date = as_date(dmy_hm(date)))%>%
  select(date, clot_oat, ouv_oat)
########## OK ECART DE TAUX OAT BUND 10 ans ################
oat_bund_exp = oat_10_exp %>% #on crée un df avec les écarts de taux et la variation dans le temps
  full_join(bund_10_exp, by = "date") %>% #on groupe
  arrange(date) %>% #on trie par date
  mutate (ecart_taux_clot = clot_oat - clot_bund,#on calcule l'ecart de taux
          ecart_taux_ouv = ouv_oat - ouv_bund,
          log_ecart_taux = log(ecart_taux_clot),
          varia_ecart_clot_t = ecart_taux_clot - lag(ecart_taux_clot),
          varia_ecart_clot_t_moins_1 = lag(varia_ecart_clot_t,1),
          varia_ecart_ouv_clot = ecart_taux_ouv - lag(ecart_taux_clot) ) %>% #on calcule la variation de l'ecart de taux
  filter(!is.na(varia_ecart_clot_t)) %>% #on retire les NA dans la colonne variation
  filter(!is.na(varia_ecart_ouv_clot))
########## OK BTP 10 ans ######
btp_10_exp = btp_10 %>%
  rename(date=date,
         ouv_btp=ouv,
         haut_btp=haut,
         bas_btp=bas,
         clot_btp=clot,
         vol_btp=vol,
         devise_btp=devise)%>%
  select(-c(...8, devise_btp, vol_btp))%>%
  mutate(date = as_date(dmy_hm(date)))%>%
  select(date, clot_btp, ouv_btp)
########## OK ECART DE TAUX BTP BUND 10 ans : ENDOGENEITE #######
btp_bund_exp = btp_10_exp %>% #on crée un df avec les écarts de taux et la variation dans le temps
  full_join(bund_10_exp, by = "date") %>% #on groupe
  arrange(date) %>% #on trie par date
  mutate (ecart_taux_clot_btp = clot_btp - clot_bund,#on calcule l'ecart de taux
          ecart_taux_ouv_btp = ouv_btp - ouv_bund,
          varia_ecart_clot_btp_t = ecart_taux_clot_btp - lag(ecart_taux_clot_btp),
          varia_ecart_clot__btp_t_moins_1 = lag(varia_ecart_clot_btp_t,1),
          varia_ecart_ouv_btp_clot = ecart_taux_ouv_btp - lag(ecart_taux_clot_btp) ) %>% #on calcule la variation de l'ecart de taux
  filter(!is.na(varia_ecart_clot_btp_t)) %>% #on retire les NA dans la colonne variation
  filter(!is.na(varia_ecart_ouv_btp_clot))%>%
  select(-c(clot_bund, ouv_bund))
########## OK TAUX SANS RISQUE ########
taux_sans_risque_exp = taux_sans_risque %>%
  rename(date=Date,
         ouv_tsr=Ouv.,
         haut_tsr=`Plus Haut`,
         bas_tsr=`Plus Bas`,
         clot_tsr=Dernier)%>%
  mutate(date = as_date(dmy(date)))%>%
  mutate(
    clot_tsr = as.numeric(gsub(",", ".", clot_tsr)),
    ouv_tsr  = as.numeric(gsub(",", ".", ouv_tsr))
  ) %>%
  arrange(date) %>%
  select(date, clot_tsr, ouv_tsr)%>%
  mutate(varia_tsr_clot = clot_tsr - lag(clot_tsr),
         varia_tsr_ouv = ouv_tsr-lag(ouv_tsr),
         varia_tsr_ouv_clot = ouv_tsr-lag(clot_tsr))
########## OK T-BONDS à 2 ans ############
t_bonds_2_exp = t_bonds_2 %>%
  rename(date=date,
         ouv_tbonds=ouv,
         haut_tbonds=haut,
         bas_tbonds=bas,
         clot_tbonds=clot,
         vol_tbonds=vol,
         devise_tbonds=devise)%>%
  select(-c(...8, devise_tbonds))%>%
  mutate(date = as_date(dmy_hm(date)))%>%
  select(date, ouv_tbonds, clot_tbonds)%>%
  arrange(date)%>%
  mutate(varia_t_bonds_clot = clot_tbonds - lag(clot_tbonds),
         varia_t_bonds_ouv = ouv_tbonds - lag(ouv_tbonds),
         varia_t_bonds_tmoins1 = lag(varia_t_bonds_clot))
########## OK CAC 40 ##################  
cac40_exp = cac40 %>% #exprimé en points
  rename(date=date,
         ouv_cac40=ouv,
         haut_cac40=haut,
         bas_cac40=bas,
         clot_cac40=clot,
         vol_cac40=vol,
         devise_cac40=devise)%>%
  select(-c(...8, devise_cac40))%>%
  mutate(date = as_date(dmy_hm(date))) %>% 
  select(date, clot_cac40, ouv_cac40) %>% #on ne garde que la valeur de cloture
  arrange(date)%>% #on trie en fonction de la date
  mutate(log_ret_cac40 = log(clot_cac40)-log(lag(clot_cac40)),
         varia_cac40_t = clot_cac40 - lag(clot_cac40)) %>% #calcul du log-return
  filter(!is.na(log_ret_cac40))
########## OK TAUX DE CHANGE ############
eur_usd_exp = eur_usd %>% #exprimé en USD
  rename(date=date,
         ouv_eurusd=ouv,
         haut_eurusd=haut,
         bas_eurusd=bas,
         clot_eurusd=clot,
         vol_eurusd=vol,
         devise_eurusd=devise)%>%
  select(-c(...8, devise_eurusd, vol_eurusd))%>%
  mutate(date = as_date(dmy_hm(date))) %>%
  select(date, clot_eurusd, ouv_eurusd) %>%
  arrange(date) %>%
  mutate(log_ret_eurusd = log(clot_eurusd)-log(lag(clot_eurusd)),
         varia_eurusd_t = clot_eurusd - lag(clot_eurusd),
         varia_eurusd_t_moins_1 = lag(varia_eurusd_t, 1)) %>%
  filter(!is.na(log_ret_eurusd))
########## OK PRIX PETROLE ##############
petrole_exp = petrole %>% #exprimé en USD
  rename(date=date,
         ouv_petrole=ouv,
         haut_petrole=haut,
         bas_petrole=bas,
         clot_petrole=clot,
         vol_petrole=vol,
         devise_petrole=devise)%>%
  select(-c(...8, devise_petrole))%>%
  mutate(date = as_date(dmy_hm(date))) %>%
  select(date, clot_petrole, ouv_petrole) %>%
  arrange(date) %>%
  mutate(log_ret_petrole = log(clot_petrole)-log(lag(clot_petrole)),
         varia_petrole_t = clot_petrole - lag(clot_petrole),
         varia_petrole_t_moins_1 = lag(varia_petrole_t, 1)) %>% 
  filter(!is.na(log_ret_petrole))
########## OK S&P 500 ####################
sp500_exp = sp500 %>% #exprimé en points
  rename(date=date,
         ouv_sp500=ouv,
         haut_sp500=haut,
         bas_sp500=bas,
         clot_sp500=clot,
         vol_sp500=vol,
         devise_sp500=devise)%>%
  select(-c(...8, devise_sp500, vol_sp500))%>%
  mutate(date = as_date(dmy_hm(date))) %>% 
  select(date, clot_sp500,ouv_sp500) %>% #on ne garde que la valeur de cloture
  arrange(date)%>% #on trie en fonction de la date
  mutate(log_ret_sp500 = log(clot_sp500)-log(lag(clot_sp500)), #calcul du log-retunr
         varia_sp500_t = clot_sp500 -lag(clot_sp500),
         varia_sp500_t_moins_1 = lag(varia_sp500_t, 1)) %>%
  filter(!is.na(log_ret_sp500))
########## OK TAUX DES OPERATIONS PRINCIPALES DE REFINANCEMENT ##################
taux_refi_exp = taux_refi %>%
  rename(date=DATE,
         taux_ope_refi = `Main refinancing operations - Minimum bid rate/fixed rate (date of changes) - Level (FM.D.U2.EUR.4F.KR.MRR_RT.LEV)`)%>%
  select(-c(`TIME PERIOD`)) %>%
  mutate(taux_ope_refi = as.numeric(taux_ope_refi)) %>%
  arrange (date) %>% #on trie en fonction de la date
  mutate(varia_taux_refi_t = taux_ope_refi - lag(taux_ope_refi),
         varia_taux_refi_t_moins_1 = lag(varia_taux_refi_t, 1)) %>%
  filter(!is.na(varia_taux_refi_t))
########## OK VIX ##############
vix_exp = vix %>% #exprimé en USD
  rename(date=date,
         ouv_vix=ouv,
         haut_vix=haut,
         bas_vix=bas,
         clot_vix=clot,
         vol_vix=vol,
         devise_vix=devise)%>%
  select(-c(...8,devise_vix,vol_vix))%>%
  mutate(date = as_date(dmy_hm(date))) %>%
  select(date, clot_vix, ouv_vix) %>% #garde la valeur de cloture
  arrange(date) %>% #on trie en fonction de la date
  mutate(log_ret_vix = log(clot_vix)-log(lag(clot_vix)),
         varia_vix_t = clot_vix-lag(clot_vix), 
         varia_vix_t_moins_1 = lag(varia_vix_t, 1)) %>% #calcul du log-return
  filter(!is.na(log_ret_vix))
########## OK EUROSTOXX ##########
eurostoxx_exp = eurostoxx %>% #exprimé en points
  rename(date=date,
         ouv_eurostoxx=ouv,
         haut_eurostoxx=haut,
         bas_eurostoxx=bas,
         clot_eurostoxx=clot,
         vol_eurostoxx=vol,
         devise_eurostoxx=devise)%>%
  select(clot_eurostoxx, date, ouv_eurostoxx) %>%
  mutate(date = as_date(dmy_hm(date)))%>%
  arrange(date) %>%
  mutate(log_ret_eurostoxx = log(clot_eurostoxx)-log(lag(clot_eurostoxx)),
         varia_eurostoxx_t = clot_eurostoxx - lag(clot_eurostoxx),
         varia_eurostoxx_t_moins_1 = lag(varia_eurostoxx_t))
################################################################################

############### CONSTITUTION DE LA BASE D'INCERTITUDE ##########################
######### INCERTITUDE BAKER ###########
indice_incertitude_baker_exp = indice_incertitude_baker%>%
  mutate(date = as.Date(date, format = "%Y-%m-%d"))%>%
  arrange(date)%>%
  mutate(varia_baker = indice_incertitude-lag(indice_incertitude))
######### INCERTITUDE SOVCISS ############
sovciss_incertitude_exp =sovciss_incertitude%>%
  rename(indice_sovciss=`NEW SovCISS - Composite Indicator of Sovereign Stress France (CISS.D.FR.Z0Z.4F.EC.SOV_CIN.IDX)`,
         date = DATE)%>%
  arrange(date)%>%
  mutate(varia_sovciss = indice_sovciss-lag(indice_sovciss)) %>%
  select(-c(`TIME PERIOD`))
######### INCERTITUDE SCOTTI ###########
traduction_mois <- c(
  "jan" = "01", "janv" = "01",
  "fév" = "02", "févr" = "02",
  "mar" = "03", "mars" = "03",
  "avr" = "04", "avri" = "04",
  "mai" = "05",
  "jun" = "06", "juin" = "06",
  "jui" = "07", "juil" = "07",
  "aoû" = "08", "août" = "08",
  "sep" = "09", "sept" = "09",
  "oct" = "10", "octo" = "10",
  "nov" = "11", "nove" = "11",
  "déc" = "12", "déce" = "12"
)

indice_incertitude_scotti_exp = indice_incertitude_scotti %>%
  rename(indice_scotti_incertitude = EU) %>%
  separate(date, into = c("jj", "mm", "aa"), sep = "-", remove = FALSE) %>%   # On sépare le texte en 3 colonnes : jour, mois, annee (ex: "25", "avr", "21")
  mutate(mm = str_to_lower(mm),
         mm = str_remove_all(mm, "\\.")) %>%   # On nettoie le texte du mois (minuscules et sans point)
  mutate(mm_num = traduction_mois[mm]) %>%   # On remplace le texte du mois par son numéro (ex: "avr" devient "04")
  mutate(date_propre = paste0("20", aa, "-", mm_num, "-", jj)) %>%   # On recrée une date propre au format ISO (AAAA-MM-JJ) # Si l'année est "21", on ajoute "20", si c'est "03" on ajoute "20"
  mutate(date = as.Date(date_propre)) %>% # On convertit enfin en VRAI format date (as.Date sur du YYYY-MM-DD ne plante JAMAIS)
  select(-jj, -mm, -aa, -mm_num, -date_propre) %>%  # On nettoie les colonnes temporaires et on termine
  arrange(date) %>%
  mutate(varia_scotti_incertitude = indice_scotti_incertitude - lag(indice_scotti_incertitude))

######### INDICE SURPRISE SCOTTI ##########
indice_surprise_scotti_exp = indice_surprise_scotti %>%
  rename(indice_scotti_surprise = EU) %>%
  separate(date, into = c("jj", "mm", "aa"), sep = "-", remove = FALSE) %>%   # On sépare le texte en 3 colonnes : jour, mois, annee (ex: "25", "avr", "21")
  mutate(mm = str_to_lower(mm),
         mm = str_remove_all(mm, "\\.")) %>%   # On nettoie le texte du mois (minuscules et sans point)
  mutate(mm_num = traduction_mois[mm]) %>%   # On remplace le texte du mois par son numéro (ex: "avr" devient "04")
  mutate(date_propre = paste0("20", aa, "-", mm_num, "-", jj)) %>%   # On recrée une date propre au format ISO (AAAA-MM-JJ) # Si l'année est "21", on ajoute "20", si c'est "03" on ajoute "20"
  mutate(date = as.Date(date_propre)) %>% # On convertit enfin en VRAI format date (as.Date sur du YYYY-MM-DD ne plante JAMAIS)
  select(-jj, -mm, -aa, -mm_num, -date_propre) %>%  # On nettoie les colonnes temporaires et on termine
  arrange(date) %>%
  mutate(varia_scotti_surprise = indice_scotti_surprise - lag(indice_scotti_surprise))
################################################################################

############### CONSTITUTION DE LA BASE DE DONNEES MACRO #######################
######### OK CLIMAT DES AFFAIRES #########
climat_affaires = climat_affaires[-c(1:3),-3] #Je retire les lignes et colonnes inutiles
climat_affaires_exp = climat_affaires %>%
  rename(date = Libellé,
         indicateur_climat = `Indicateur du climat des affaires - Tous secteurs - France métropolitaine`) %>%
  mutate(date = as_date(ymd(date))) %>%
  mutate(indicateur_climat = as.numeric(indicateur_climat)) %>%
  arrange(date)%>%
  mutate(varia_climat = indicateur_climat - lag(indicateur_climat))
######### OK IPC #############
ipc = ipc[-c(1:3),-3]
ipc_exp = ipc %>%
  rename(date2 = Libellé,
         indice_ipc = `Indice des prix à la consommation - Base 2025 - Ensemble des ménages - France - Nomenclature Coicop : 00 - Ensemble`,
         date = ...4) %>%
  select(-c(date2)) %>% 
  mutate(date = as_date(dmy(date))) %>%
  mutate(indice_ipc=as.numeric(indice_ipc))%>%
  arrange(date)%>%
  mutate(varia_ipc = indice_ipc-lag(indice_ipc))

######### OK RETOURNEMENT CONJONCTURE ############
retourn_conjonct = retourn_conjonct[-c(1:3),-3]
retourn_conjonct_exp = retourn_conjonct %>%
  rename(date = Libellé,
         indicateur_retourn = `Indicateur de retournement conjoncturel - Tous secteurs - France métropolitaine`) %>%
  mutate(date = as_date(ymd(date))) %>%
  mutate(indicateur_retourn = as.numeric(indicateur_retourn)) %>%
  arrange(date)%>%
  mutate(varia_retourn = indicateur_retourn - lag(indicateur_retourn))
######### DETTE ET DEFICIT ###########
dette_deficit_exp = dette_deficit %>%
  mutate(date= as_date(dmy(date_publication))) %>%
  select(déficit_.PIB, déficit_Md., dette_.PIB, dette_Md.,date)
################################################################################

############### CONSTITUTION DE LA BASE DE DONNEES DES ANNONCES et CHOCS #######
######### OK IMPORT DATE ANNONCES BUDG. ############
annonces_budg = read_csv2("annonces_budg.csv") %>%
  mutate(date = dmy(date))
######### OK IMPORT CHOC POLITIQUE ########
# Importation de la BDD choc politique
choc_politique = read_csv2("CHOC_POLITIQUE.csv") %>%
  mutate(date = dmy(date))

######### OK BDD ANNONCES ET CHOCS ########
annonces_chocs_exp = annonces_budg %>%
  full_join(choc_politique, by = "date") %>%
  mutate(dp_2 = if_else(date == as.Date("2020-03-17"), 1, 0),
         plfr_2_2020 = if_else(date == as.Date("2020-04-20"), 1, 0),
         plfr_3_2020 = if_else(date == as.Date("2020-07-20"), 1, 0),
         cm_19_pr = if_else(date == as.Date("2020-09-03"), 1, 0),
         plf_2021 = if_else(date == as.Date("2020-09-28"), 1, 0),
         plfr_4_2020 = if_else(date == as.Date("2020-11-17"), 1, 0),
         plfr_1_2021 = if_else(date == as.Date("2021-06-28"), 1, 0),
         plfr_2_2021 = if_else(date == as.Date("2021-11-24"), 1, 0),
         plf_2022 = if_else(date == as.Date("2021-09-22"), 1, 0),
         dp_12 = if_else(date == as.Date("2022-03-03"), 1, 0),
         plfr_1_2022 = if_else(date == as.Date("2022-08-03"), 1, 0),
         plfr_2_2022 = if_else(date == as.Date("2022-11-17"), 1, 0),
         plf_2023 = if_else(date == as.Date("2022-09-26"), 1, 0),
         plf_2024 = if_else(date == as.Date("2023-09-27"), 1, 0),
         plf_2025 = if_else(date == as.Date("2024-10-10"), 1, 0),
         plf_2026 = if_else(date == as.Date("2025-10-14"), 1, 0)) %>% #Annonces budgétaires
  mutate(motion_retraite = if_else(date == as.Date("2023-03-21"), 1, 0),
         dissolution = if_else(date == as.Date("2024-06-10"), 1, 0),
         deficit_excessif = if_else(date == as.Date("2024-07-26"), 1, 0),
         chute_barnier = if_else(date == as.Date("2024-12-05"), 1, 0),
         chute_bayrou = if_else(date == as.Date("2025-09-09"), 1, 0),
         demission_lecornu = if_else(date == as.Date("2025-10-06"), 1, 0)) #Chocs politiques
  
################################################################################

############### CONSTITUTION DE LA BDD SUR LES CAS COVID: -PERF => AIC###########
######## MODIFICIATION DE BASE 
covid_19_prop = covid_19_prop%>%
  rename(date = Day,
         cas_fr = `New cases (per 1M)`)%>%
  select(date, cas_fr)

######## FAIRE LES VARIATIONS HEBDOMADAIRES
premier_dimanche <-covid_19_prop %>%
  filter(wday(date) == 1) %>% # En R, wday == 1 correspond au dimanche
  summarise(min_date = min(date)) %>%
  pull(min_date)

# 2. On applique le calcul sur ton dataframe
covid_19_prop_exp <- covid_19_prop %>%
  arrange(date) %>%
  mutate(
    semaine = if_else(
      date < premier_dimanche, 
      premier_dimanche, 
      floor_date(date, unit = "week")
    )
  ) %>%
  group_by(semaine) %>%
  summarise(
    mesure_hebdo = first(cas_fr)
  ) %>%
  mutate(
    var_covid = mesure_hebdo - lag(mesure_hebdo),
  )%>%
  filter(!is.na(var_covid))

########## PERMETTRE UNE EXTENSION SANS BIAIS
date_limite = as.Date("2023-07-02") 

# --- ÉTAPE 2 : Créer le calendrier quotidien vide ---
calendrier_quotidien = data.frame(
  date = seq(from = min(covid_19_prop$date), to = date_limite, by = "day")
)

# --- ÉTAPE 3 : Fusionner et étendre les valeurs ---
covid_19_prop_exp = calendrier_quotidien %>%
  mutate(semaine = floor_date(date, unit = "week")) %>%
  left_join(covid_19_prop_exp, by = "semaine") %>%
  fill(mesure_hebdo, var_covid, .direction = "down")

################################################################################

############## CONSTITUTION DE LA BDD INTEGRALE ################################
df_total = cac40_exp %>%
  full_join(btp_bund_exp, by="date")%>%
  full_join(t_bonds_2_exp, by="date")%>%
  full_join(taux_sans_risque_exp, by="date")%>%
  full_join(oat_bund_exp, by ="date") %>%
  full_join(vix_exp, by = "date") %>%
  full_join(taux_refi_exp, by = "date") %>%
  full_join(petrole_exp, by = "date") %>%
  full_join(eur_usd_exp, by = "date") %>%
  full_join(sp500_exp, by = "date") %>%
  full_join(eurostoxx_exp, by = "date") %>%
  full_join(climat_affaires_exp, by = "date") %>%
  full_join(ipc_exp, by ="date") %>%
  full_join(retourn_conjonct_exp, by = "date") %>%
  full_join(annonces_chocs_exp, by = "date") %>%
  full_join(covid_19_prop_exp, by = "date")%>%
  full_join(indice_incertitude_baker_exp, by ="date")%>%
  full_join(sovciss_incertitude_exp, by="date")%>%
  full_join(indice_incertitude_scotti_exp, by="date")%>%
  full_join(indice_surprise_scotti_exp, by="date")%>%
  full_join(dette_deficit_exp, by="date")%>%
  arrange(date) %>%
  mutate(indice_scotti_incertitude = replace_na(indice_scotti_incertitude, 0),
         varia_scotti_incertitude = replace_na(varia_scotti_incertitude, 0),
         indice_scotti_surprise = replace_na(indice_scotti_surprise, 0),
         varia_scotti_surprise = replace_na(varia_scotti_surprise, 0)) %>%
# MANIP SUR LES ANNONCES ET CHOCS #
  mutate(annonces_budg = replace_na(annonces_budg, 0),
         chocs_politiques = replace_na(chocs_politiques, 0),
         dp_2 = replace_na(dp_2, 0),
         plfr_2_2020 = replace_na(plfr_2_2020, 0),
         plfr_3_2020 = replace_na(plfr_3_2020, 0),
         cm_19_pr = replace_na(cm_19_pr, 0),
         plf_2021 = replace_na(plf_2021, 0),
         plfr_4_2020 = replace_na(plfr_4_2020, 0),
         plfr_1_2021 = replace_na(plfr_1_2021, 0),
         plfr_2_2021 = replace_na(plfr_2_2021, 0),
         plf_2022 = replace_na(plf_2022, 0),
         dp_12 = replace_na(dp_12, 0),
         plfr_1_2022 = replace_na(plfr_1_2022, 0),
         plfr_2_2022 = replace_na(plfr_2_2022, 0),
         plf_2023 = replace_na(plf_2023, 0),
         plf_2024 = replace_na(plf_2024, 0),         
         plf_2025 = replace_na(plf_2025, 0),
         plf_2026 = replace_na(plf_2026, 0),
         motion_retraite = replace_na(motion_retraite, 0),
         dissolution = replace_na(dissolution, 0),
         deficit_excessif = replace_na(deficit_excessif, 0),
         chute_barnier = replace_na(chute_barnier, 0),
         chute_bayrou = replace_na(chute_bayrou, 0),
         demission_lecornu = replace_na(demission_lecornu, 0)
         )%>%
# MANIP SUR LES DONNEES MACRO CAR MOINS FREQUENTES #
  fill(dette_Md., .direction="down")%>%
  fill(dette_.PIB, .direction="down")%>%
  fill(déficit_Md., .direction="down")%>%
  fill(déficit_.PIB, .direction="down")%>%
  fill(indice_incertitude, .direction="down")%>%
  fill(varia_baker, .direction="down")%>%
  fill(indice_ipc, .direction = "down")%>%
  fill(indicateur_climat, .direction = "down")%>%
  fill(indicateur_retourn, .direction = "down") %>%
  fill(varia_ipc, .direction = "down") %>%
  fill(varia_climat, .direction = "down") %>%
  fill(varia_retourn, .direction = "down") %>%
  fill(mesure_hebdo, .direction = "down") %>%
  mutate(mesure_hebdo = replace_na(mesure_hebdo, 0),
         var_covid = replace_na(var_covid, 0))%>%
  select(-c(semaine))%>%
  filter(date >= as.Date("2020-03-01") & date <= as.Date("2026-02-27"))%>%
  mutate(annonces_global = if_else(if_any(c(dp_2, plfr_2_2020, plfr_3_2020,
                 cm_19_pr, plf_2021, plfr_4_2020,
                 plfr_1_2021, plfr_2_2021, plf_2022,
                 dp_12, plfr_1_2022, plfr_2_2022, plf_2023,
                 plf_2024, plf_2025, plf_2026), ~ .x == 1), 1, 0))%>%
  mutate(d_covid = ifelse(date >= as.Date("2020-03-01") & 
                            date <= as.Date("2020-12-31"), 1, 0))

################################################################################

############# EXPORTATION DE LA BASE DE DONNEES ############
write.csv2(df_total, file = "bdd_totale.csv", row.names = FALSE)
