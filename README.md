# Mémoire de Recherche M1 — Annonces de politique budgétaire et signaux sur l'état de l'économie

**Auteure :** Amandine Angonnet  
**Encadrement :** Fabien Labondance et Chouaib Jouf - CRESE — Université Marie et Louis Pasteur

## 📌 Présentation et Problématique
**Question de recherche :** Dans quelle mesure les signaux budgétaires et les chocs politiques entre 2020 et 2026 influencent-ils la perception du risque souverain et la dynamique des marchés ?

Ce projet de recherche étudie la réaction des marchés financiers et la perception du risque souverain face aux annonces budgétaires et aux chocs politiques nationaux en France sur la période 2020–2026. 
L'analyse repose sur la théorie de la signalisation (signaling models) pour tester dans quelle mesure les annonces publiques modifient les anticipations des investisseurs sur la trajectoire des finances publiques et la stabilité institutionnelle.

## 🛠️ Données et Traitement Économétrique
### 1. Données mobilisées
L'étude s'appuie sur une base de données financière haute fréquence construite sous R :
* Spread OAT-Bund (10 ans) : Mesure du risque souverain et de la prime de risque de la France par rapport à l'Allemagne.
* Indice CAC 40 : Rendements et réactions du marché boursier français.
* Indice VIX : Indicateur de la volatilité implicite et de l'aversion au risque mondiale.
* Base d'événements politiques et budgétaires : Recensement des annonces officielles, discours budgétaires et chocs politiques majeurs.

### 2. Démarche méthodologique
* Nettoyage et structuration de la base : Alignement temporel des séries et gestion des jours ouvrés.
* Étude d'événements (*Event Study*)
* Modélisation économétrique : Estimation des réactions selon la nature des annonces (mesures restrictives vs. expansionnistes / chocs institutionnels) et les chocs individuels.


## 🔑 Résultats Principaux
* **Sensibilité asymétrique de la dette souveraine (Spread OAT-Bund) :** 
Mise en évidence d'une asymétrie de réaction entre annonces de consolidation budgétaire et mesures d'expansion.
L'instabilité politique génère un coût économique direct matérialisé par une hausse persistante de la prime de risque souverain.

* **Déconnexion relative du marché boursier (CAC 40) :**
Aucune réaction statistiquement significative n'a été détectée sur l'indice CAC 40 à la suite d'annonces budgétaires nationales.
Les grandes capitalisations françaises affichent une forte déconnexion vis-à-vis des décisions politiques internes, structurée par leur exposition et leurs revenus internationaux.

* **Dominance des chocs mondiaux sur la volatilité (VIX) :**
Le VIX demeure imperméable à l'actualité politique et budgétaire française, répondant quasi-exclusivement aux chocs macroéconomiques et géopolitiques globaux.

## 📁 Contenu du dépôt
* `Memoire_M1_Amandine_Angonnet.pdf` : Texte intégral du mémoire.
* `scripts/` : Codes R utilisés pour le traitement des séries temporelles et la modélisation économétrique.

## Outils utilisés
* **Langage :** R (RStudio)
