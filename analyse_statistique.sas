/**********************************/
/*TP-PROJET_B2_BDS_SAS*/
/* Christian BOBETH*/
/*18/11/2026*/
/*Avancer dans le projet*/
/**********************************/
/* Importation des données sous SAS*/
/* Adapter le chemin DATAFILE à votre environnement SAS avant exécution. */
PROC IMPORT DATAFILE='/chemin/vers/5. Maladies_cardio_vasculaires.xlsx'
  OUT=Maladies_cardio_vasculaires
  DBMS=XLSX
  REPLACE;
  GETNAMES=YES;
RUN;

/*Création de la nouvelle table Ratio*/
Data Nouvelle_variable1;
  set Maladies_cardio_vasculaires;
  Ratio = Chol/hdl;
  label ratio = "ratio";

/*Initialisation de l'interpretation ratio*/
PROC FORMAT;
  VALUE interpretation
     1 = "Optimal"
     2 = "Normal"
     3 = "À surveiller"
     4 = "Élevé";
RUN;

DATA Nouvelle_variable2;
  SET Nouvelle_variable1;

/* Conditions pour les hommes */
  IF Gender = "male" AND NOT MISSING(ratio) THEN DO;
    IF ratio < 3.5 THEN interpretation_ratio = 1;
    ELSE IF ratio <= 5 THEN interpretation_ratio = 2;
    ELSE IF ratio <= 6 THEN interpretation_ratio = 3;
    ELSE interpretation_ratio = 4;
  END;

/* Conditions pour les femmes */
  ELSE IF Gender = "female" AND NOT MISSING(ratio) THEN DO;
    IF ratio < 3.5 THEN interpretation_ratio = 1;
    ELSE IF ratio <= 4.5 THEN interpretation_ratio = 2;
    ELSE IF ratio <= 5.5 THEN interpretation_ratio = 3;
    ELSE interpretation_ratio = 4;
  END;

/* Application du format personnalisé */
  FORMAT interpretation_ratio interpretation.;
RUN;

/*Analyse descriptive univariée*/
PROC CONTENTS DATA=Nouvelle_variable2;
RUN;

/*Variables quantitatives*/
PROC MEANS DATA=Nouvelle_variable2
  N NMISS MEAN MEDIAN STD MIN Q1 Q3 MAX;
  VAR Chol hdl ratio;
RUN;

/* la distribution, les valeurs extrêmes, l'asymétrie et la normalité* */
PROC UNIVARIATE DATA=Nouvelle_variable2;
  VAR Chol hdl ratio;
  HISTOGRAM / NORMAL;
RUN;

/*Boite à moustache*/
PROC SGPLOT DATA=Nouvelle_variable2;
  VBOX ratio;
RUN;

/*Variables qualitatives*/
PROC FREQ DATA=Nouvelle_variable2;
  TABLES Gender interpretation_ratio / MISSING;
RUN;

/*Représentation Graphique */
PROC SGPLOT DATA=Nouvelle_variable2;
  VBAR interpretation_ratio / DATALABEL;
RUN;

/*Analyse descriptive bivariée*/
/*Deux variables quantitatives*/
PROC CORR DATA=Nouvelle_variable2 PEARSON SPEARMAN;
  VAR Chol hdl;
RUN;

/*Représentation graphique*/
PROC SGPLOT DATA=Nouvelle_variable2;
  SCATTER X=hdl Y=Chol;
  REG X=hdl Y=Chol;
RUN;

/*Quantitative et qualitative*/
PROC MEANS DATA=Nouvelle_variable2 N MEAN MEDIAN STD MIN MAX;
  CLASS Gender;
  VAR ratio;
RUN;

/*Représentation graphique*/
PROC SGPLOT DATA=Nouvelle_variable2;
  VBOX ratio / CATEGORY=Gender;
RUN;

/*Qualitative et qualitative*/
PROC FREQ DATA=Nouvelle_variable2;
  TABLES Gender*interpretation_ratio;
RUN;

/*Test du Chi-Deux*/
PROC FREQ DATA=Nouvelle_variable2;
  TABLES Gender*interpretation_ratio / CHISQ EXPECTED;
RUN;

/*Représentation graphique*/
PROC SGPLOT DATA=Nouvelle_variable2;
  VBAR interpretation_ratio / GROUP=Gender GROUPDISPLAY=CLUSTER;
RUN;

/* TEST DE STUDENT APPARIE */
/* Verification de la normalite des differences */
DATA Verification_student;
  SET Nouvelle_variable2;
  difference = chol - hdl;
RUN;

PROC UNIVARIATE DATA=Verification_student NORMAL;
  VAR difference;
  HISTOGRAM / NORMAL;
  QQPLOT / NORMAL(MU=EST SIGMA=EST);
RUN;

/* Test de Student apparie */
PROC TTEST DATA=Nouvelle_variable2;
  PAIRED chol*hdl;
RUN;

/* Test du Chi-Deux */
PROC FREQ DATA=Nouvelle_variable2;
  TABLES location*interpretation_ratio / CHISQ EXPECTED;
RUN;

/* Representation graphique */
PROC SGPLOT DATA=Nouvelle_variable2;
  VBAR location / GROUP=interpretation_ratio
  GROUPDISPLAY=CLUSTER DATALABEL;
RUN;

/* REGRESSION LINEAIRE SIMPLE */
/* Variable explicative : age */
/* Variable a expliquer : chol */
/* 1. Verification de la linearite */
PROC SGPLOT DATA=Nouvelle_variable2;
  SCATTER X=age Y=chol;
  REG X=age Y=chol;
RUN;

/* 2. Estimation preliminaire du modele */
PROC REG DATA=Nouvelle_variable2;
  MODEL chol = age;
  OUTPUT OUT=Verification_regression
     P=prediction R=residu COOKD=cook;
RUN;
QUIT;

/* 3. Verification de la normalite des residus */
PROC UNIVARIATE DATA=Verification_regression NORMAL;
  VAR residu;
  HISTOGRAM / NORMAL;
  QQPLOT / NORMAL(MU=EST SIGMA=EST);
RUN;

/* 4. Verification de l'homoscedasticite */
PROC SGPLOT DATA=Verification_regression;
  SCATTER X=prediction Y=residu;
  REFLINE 0 / AXIS=Y;
RUN;

/* 5. Verification des identifiants repetes */
PROC SQL;
  SELECT id, COUNT(*) AS effectif
  FROM Nouvelle_variable2
  GROUP BY id
  HAVING COUNT(*) > 1;
QUIT;

/* 6. Verification des observations influentes */
PROC SGPLOT DATA=Verification_regression;
  SCATTER X=id Y=cook;
RUN;

/* 7. Regression lineaire et intervalles de confiance */
PROC REG DATA=Nouvelle_variable2;
  MODEL chol = age / CLB;
RUN;
QUIT;
