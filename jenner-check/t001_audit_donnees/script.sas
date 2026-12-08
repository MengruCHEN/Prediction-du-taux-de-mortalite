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
PROC CORR DATA = CANCER_DATA5 NOMISS PEARSON; VAR studyPerCap povertyPercent medIncome; RUN;
TITLE "Pauvreté vs nombre d’essais cliniques";
PROC SGPLOT DATA = CANCER_DATA4;
	SCATTER X = studyPerCap Y = povertyPercent;
	XAXIS GRID;
	YAXIS GRID;
RUN;
* On pensait que le lien était fort entre pauvreté/revenu et le nombre d'essaie clinique
  En comparant on voit que les régions qui font le moins de test clinique
  ne sont pas forcément les plus pauvres;
