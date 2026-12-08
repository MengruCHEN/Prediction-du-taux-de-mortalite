/************************************************************************/
/* Programme : Prédiction des taux de mortalité par région avec SAS     */
/* Auteur    : Mengru CHEN, Chuyao LU, Sina MBAYE, Edimah SONGO         */
/* Date      : 20/12/2021                                               */
/************************************************************************/


/********************************************************/
/*          1-Import des données                                                                                    */
/********************************************************/

* 3047 observations et 34 variables;


/********************************************************/
/*          2-Audit des données                                                                                      */
/********************************************************/

/* Voir la structure générale des variables */
PROC CONTENTS DATA = CANCER_DATA order = varnum; RUN;
* La plupart des variables sont numériques 
  sauf de binnedInc qui est un intervalle et geography;

/* Je vérifie l'absence de doublons */
PROC SORT DATA = CANCER_DATA nodupkey out = temp dupout = doublons; By Geography; RUN; 
* Aucun doublon : une ligne de résultat par lieu;
* La clé primaire est Geography;

/* Créer une variable Region qui facilitera l'analyse par la suite */
DATA CANCER_DATA2;
	SET CANCER_DATA;                    
	Region = substr(Geography,index(Geography,',')+2);  
RUN;

/* Observation des variables qualitatives */
PROC FREQ DATA = CANCER_DATA2 order = freq; TABLE binnedInc Region; RUN;
* Il y a des régions qui possèdent qu'un seul county : problème;

/* Correction de pb de nom de région */
DATA CANCER_DATA3;
SET CANCER_DATA2;
	IF Region = "North Carolin" THEN Region = "North Carolina";
	IF Region = "North Caroli"  THEN Region = "North Carolina";
	IF Region = "South Carolin" THEN Region = "South Carolina";
	IF Region = "South Caroli"  THEN Region = "South Carolina";
	IF Region = ""				THEN Region = "Alaska";
	IF Region = "Alask"			THEN Region = "Alaska";
	IF Region = "Ala"			THEN Region = "Alaska";
	IF Region = "Californi"		THEN Region = "California";
	IF Region = "Minneso"		THEN Region = "Minnesota";
	IF Region = "Mississip"		THEN Region = "Mississippi";
	IF Region = "Pennsylvan"	THEN Region = "Pennsylvania";
	IF Region = "New Hampshir"	THEN Region = "New Hampshire";
	IF Region = "North Dakot"	THEN Region = "North Dakota";
	IF Region = "Louisian"		THEN Region = "Louisiana";
	IF Region = "Loui"			THEN Region = "Louisiana";
	IF Region = "District of"	THEN DELETE;
RUN;

PROC FREQ DATA = CANCER_DATA3 NLEVELS ORDER = freq ; TABLE Region; RUN;
* Il y a bien maintenant 50 états;

/* Observation des variables quantitatives */
PROC MEANS DATA = CANCER_DATA3 N NMISS MIN Q1 MEDIAN MEAN Q3 MAX;
VAR TARGET_deathRate avgAnnCount avgDeathsPerYear incidenceRate 
    medIncome popEst2015 povertyPercent studyPerCap
    MedianAge MedianAgeMale MedianAgeFemale
    AvgHouseholdSize PercentMarried
    PctNoHS18_24 PctHS18_24 PctSomeCol18_24 PctBachDeg18_24 PctHS25_Over PctBachDeg25_Over 
    PctEmployed16_Over PctUnemployed16_Over
    PctPrivateCoverage PctPrivateCoverageAlone PctEmpPrivCoverage PctPublicCoverage PctPublicCoverageAlone 
    PctWhite PctBlack PctAsian PctOtherRace 
    PctMarriedHouseholds BirthRate;
RUN;

* Correction 1 : 
  La variable PctSomeCol18_24 			contient trop de valeur manquante 75%
  -> à supprimer deplus peu intéressante car connait PctBachDeg18_24
  La variable PctEmployed16_Over		contient bcp de valeur manquante   5%
  -> à supprimer car PctUnemployed16_Over fournit des informations similaires |corr|>0.65
  La variable PctPrivateCoverageAlone	contient trop de valeur manquante 19%
  -> à supprimer car PctPrivateCoverage fournit des informations similaires   |corr|>0.93
  -> au passage on peut aussi supprimer PctPublicCoverageAlone                |corr|>0.89;
PROC CORR DATA = CANCER_DATA3 NOMISS PEARSON; VAR PctEmployed16_Over PctUnemployed16_Over; RUN;
PROC CORR DATA = CANCER_DATA3 NOMISS PEARSON; 
	VAR PctPrivateCoverage PctPrivateCoverageAlone PctEmpPrivCoverage 
	PctPublicCoverage PctPublicCoverageAlone ; 
RUN;
DATA CANCER_DATA4 (DROP = PctSomeCol18_24 PctEmployed16_Over PctPrivateCoverageAlone PctPublicCoverageAlone); 
SET CANCER_DATA3; RUN;

* Correction 2 :
  Age médian max est supérieur à 100;
DATA CANCER_DATA5;
SET CANCER_DATA4;
	IF MedianAge > 100 THEN MedianAge = MedianAge/10;
RUN;

* Remarque : la variable studyPerCap contient beaucoup de 0;
DATA CANCER_SPC0; SET CANCER_DATA4 (where=(studyPerCap=0)); RUN;
PROC FREQ DATA = CANCER_SPC0; TABLE Region; RUN;
PROC FREQ DATA = CANCER_DATA5; TABLE Region; RUN;
PROC SURVEYSELECT DATA = CANCER_DATA5
                  OUTALL		
				  SAMPRATE = 70 	
                  OUT = CANCER_DATA6 (DROP = SELECTIONPROB SAMPLINGWEIGHT)
                  METHOD = SRS /* Simple Random Sample */
                  SEED = 2022; /* Graîne permettant d'obtenir tjs le même échantillon */;				
RUN;
* On prend 70% des données pour l'apprentissage et 30% pour le test;

PROC MEANS Data = CANCER_DATA6 min q1 median mean Q3 max;
Class selected;
VAR TARGET_deathRate;
RUN;
* La distribution de la mortalité moyenne est similaire aux 2 tables;

DATA APPRENTISSAGE TEST;  
SET CANCER_DATA6;
	IF SELECTED = 1 THEN OUTPUT APPRENTISSAGE;
	ELSE OUTPUT TEST;
RUN;
*WORK.APPRENTISSAGE has 2133;
*WORK.TEST has 913;


/********************************************************/
/*	5- Analyse bi-variée							 	*/
/********************************************************/

/* Analyse des variables qualitatives */
PROC ANOVA DATA = APPRENTISSAGE;
	CLASS binnedInc;
	MODEL TARGET_deathRate = binnedInc;
	MEANS binnedInc;
RUN;
QUIT;
* Le taux de mortalité dû au cancer diminue avec le revenue moyen;

PROC ANOVA DATA = APPRENTISSAGE;
	CLASS Region;
	MODEL TARGET_deathRate = Region;
	MEANS Region;
RUN;
QUIT;
* Il est vrai que certain région connait une mortalité beaucoup plus faible que d'autre
  Cela peut être expliqué par les analyses sur les variables qualitatives suivantes;

/* Analyse des variables quantitatives */

/* Coefficient de corrélation */
PROC CORR DATA = CANCER_DATA6 /*NOMISS PEARSON KENDALL SPEARMAN*/;
    VAR TARGET_deathRate avgAnnCount avgDeathsPerYear incidenceRate 
    medIncome popEst2015 povertyPercent studyPerCap
    MedianAge MedianAgeMale MedianAgeFemale
    AvgHouseholdSize PercentMarried
    PctNoHS18_24 PctHS18_24 PctBachDeg18_24 PctHS25_Over PctBachDeg25_Over 
    PctUnemployed16_Over
    PctPrivateCoverage PctEmpPrivCoverage PctPublicCoverage
    PctWhite PctBlack PctAsian PctOtherRace 
    PctMarriedHouseholds BirthRate;
RUN;
* Une corrélation proche de 1 (en valeur absolue) démontre une relation intense;
* les sorties sont le coefficient de corrélation, la p-value et la nb d'observations;
* Remarques à faire :
  - les femmes ont plus de chance de mourir à cause du cancer que les hommes
  - pauvreté, chômage et couverture publique sont des variables corrélées;


/********************************************************/
/*	6- Modélisation            				     	 	*/
/********************************************************/
* Nous allons partir sur une régression linéaire car la variable d'intérêt est continue;

PROC REG DATA = APPRENTISSAGE SIMPLE OUTEST = MODEL;
MODEL TARGET_deathRate =
	avgAnnCount avgDeathsPerYear incidenceRate 
    medIncome popEst2015 povertyPercent studyPerCap
    MedianAge MedianAgeMale MedianAgeFemale
    AvgHouseholdSize PercentMarried
    PctNoHS18_24 PctHS18_24 PctBachDeg18_24 PctHS25_Over PctBachDeg25_Over 
    PctUnemployed16_Over
    PctPrivateCoverage PctEmpPrivCoverage PctPublicCoverage
    PctWhite PctBlack PctAsian PctOtherRace 
    PctMarriedHouseholds BirthRate / SELECTION = STEPWISE SLE = 0.05 SLS = 0.05;
OUTPUT OUT = APPRENTISSAGE_OUT PREDICTED = PRED RESIDUAL = RESIDU
LCL = BORNE_INF UCL = BORNE_SUP 
COOKD = DISTANCE_COOK H = LEVIER;
RUN;
PLOT R.* NQQ.;		  /* Droite d'Henry */
PLOT R. * PREDICTED.; /* Graphe des résidus */
QUIT;

/* Modèle final */
*  après suppression de variables inutiles;
PROC REG DATA = APPRENTISSAGE SIMPLE OUTEST = MODEL;
MODEL TARGET_deathRate = incidenceRate povertyPercent MedianAgeMale PercentMarried
    PctHS18_24 PctHS25_Over PctBachDeg25_Over 
    PctUnemployed16_Over PctPrivateCoverage PctEmpPrivCoverage
    PctOtherRace PctMarriedHouseholds BirthRate / SELECTION = STEPWISE SLE = 0.05 SLS = 0.05;
OUTPUT OUT = APPRENTISSAGE_OUT PREDICTED = PRED RESIDUAL = RESIDU
LCL = BORNE_INF UCL = BORNE_SUP 
COOKD = DISTANCE_COOK H = LEVIER;
RUN;
PLOT R.* NQQ.;		  /* Droite d'Henry */
PLOT R. * PREDICTED.; /* Graphe des résidus */
QUIT;


/********************************************************/
/*	7- Validation            				     	 	*/
/********************************************************/

/* Validation du modèle avec la base de test */
DATA MODEL2;
SET MODEL;
	CLE = 1;
	
	KEEP CLE intercept 
	incidenceRate povertyPercent MedianAgeMale PercentMarried
    PctHS18_24 PctHS25_Over PctBachDeg25_Over 
    PctUnemployed16_Over PctPrivateCoverage PctEmpPrivCoverage
    PctOtherRace PctMarriedHouseholds BirthRate;
    
	RENAME	incidenceRate = B_incidenceRate 
			povertyPercent = B_povertyPercent
			MedianAgeMale = B_MedianAgeMale
			PercentMarried = B_PercentMarried
			PctHS18_24 = B_PctHS18_24
			PctHS25_Over = B_PctHS25_Over
			PctBachDeg25_Over = B_PctBachDeg25_Over
			PctUnemployed16_Over = B_PctUnemployed16_Over
			PctPrivateCoverage = B_PctPrivateCoverage
			PctEmpPrivCoverage = B_PctEmpPrivCoverage
			PctOtherRace = B_PctOtherRace
			PctMarriedHouseholds = B_PctMarriedHouseholds
			BirthRate = B_BirthRate;
RUN;

/* Créer une clé de jointure pour la fusion */
DATA TEST;
SET TEST;
	CLE = 1;
RUN;

/* Fusionner les 2 bases et calculer le Y prédit avec les paramètres des variables */
DATA RESULTATS;
MERGE TEST MODEL2;
By CLE;
Y_pred = intercept + B_incidenceRate*incidenceRate + B_povertyPercent*povertyPercent
	   + B_MedianAgeMale*MedianAgeMale + B_PercentMarried*PercentMarried
	   + B_PctHS18_24*PctHS18_24 + B_PctHS25_Over*PctHS25_Over + B_PctBachDeg25_Over*PctBachDeg25_Over
	   + B_PctUnemployed16_Over*PctUnemployed16_Over
	   + B_PctPrivateCoverage*PctPrivateCoverage + B_PctEmpPrivCoverage*PctEmpPrivCoverage
	   + B_PctOtherRace*PctOtherRace + B_PctMarriedHouseholds*PctMarriedHouseholds 
	   + B_BirthRate*BirthRate;	
residus = TARGET_deathRate - Y_pred;
RUN;

PROC MEANS DATA = RESULTATS; Var residus; RUN;
* Le résidus tend vers 0 en moyenne OK;

PROC GPLOT DATA = RESULTATS;                                                                                                          
   PLOT TARGET_deathRate*Y_pred;                                                             
RUN;                                                                                                                                    
QUIT; 
* Linéarité entre valeur prédite et valeur attendu OK;

PROC GPLOT DATA = RESULTATS;                                                                                                        
   PLOT Y_pred*residus ;                                                             
RUN;                                                                                                                                    
QUIT; 
