Libname ILE_2025 '/home/u63752988/ILE'; 

/* DISCRIPTIVE STATISTICS */ 
Proc means data=ILE_2025.SAMADULT mean std; 
var AGE_P; 
class PAINLB;
title 'Discriptive statistics for continous variable AGE'; 
run; 

/* COLLAPSING RACE VARIABLE TO HAVR ENOUGH CELLS*/ 
data ILE_2025.SAMADULT_Collapsing; 
set ILE_2025.SAMADULT; 
if MRACBPI2 =1 then RACE_GROUP = "White"; 
else if  MRACBPI2 =2 then RACE_GROUP = "Black"; 
else if  MRACBPI2 =3 then RACE_GROUP = "American Indian/Alaska Native"; 
else if  MRACBPI2 in (16,17) then RACE_GROUP = "Other/multiple"; 
else if  MRACBPI2 in (6,7,12) then RACE_GROUP = "Asian";  

/*DICHOTOMIZING ANXITY*/
if ANX_1 in (1, 2, 3,4) then ANX_BINARY = 1; /* Anxiety Present */
else if ANX_1 in (5) then ANX_BINARY = 0; /* Anxiety Absent */
else ANX_BINARY = .; /* Missing values remain missing */

/*DICHOTOMIZING DEPRESSION */
if DEP_1 in (1, 2, 3,4) then DEP_BINARY = 1; /* Depression Present */
else if DEP_1 in (5) then DEP_BINARY = 0; /* Depression Absent */
else DEP_BINARY = .; /* Missing values remain missing */

run;

Proc freq data=ILE_2025.SAMADULT_Collapsing;
Tables PAINLB*(ANX_BINARY DEP_BINARY SEX REGION DOINGLWA RACE_GROUP SMKSTAT2 HYPEV DIBEV1 ARX12MO ARX12_5 ARX12_6);
title 'Discriptive statistics for catagorical variable for Lower back pain, Anxity/Depression/Emotional problem status, Sex, Region, Employment status, Race, smoking status, diabetes, hypertension, medication use, Bought prescription drugs from 
 another country to save money, past 12 m,  Used alternative therapies to save money, past 12 m';   

/* TESTING FOR NORMALITY FOR CONTINOUS VARIABLE */
Proc univariate data=ILE_2025.SAMADULT; 
var AGE_P;
histogram AGE_P /NORMAL; 
Title 'Normality Check for Age';
run;

/* RUNNING MULTIPLE LOGESTIC REGRESSION TO CHECK FOR ASSOCIATION */

/* Crude Model for Anxiety */
proc logistic data=ILE_2025.SAMADULT_Collapsing;
    class PAINLB (ref="2") / param=ref;
    model ANX_BINARY  (event="1") = PAINLB ;
    title "Crude Model: Association Between LBP and Anxiety";
run;

/* Crude Model for Depression */
proc logistic data=ILE_2025.SAMADULT_Collapsing;
    class PAINLB (ref="2") / param=ref;
    model DEP_BINARY (event="1") = PAINLB ;
    title "Crude Model: Association Between LBP and Depression";
run;


/*MODEL 1: Running model to assesss association between lower back pain and mental health issues 
controling for confounders and including covariates*/ 

/* For anxity */ 
proc logistic data=ILE_2025.SAMADULT_Collapsing;
    class PAINLB (ref="2") /* No LBP = 2 */
          SEX (ref="2") /* Female = 2 */
          REGION (ref="1") /* Northeast = 1 */
          DOINGLWA (ref="1") /* Employed = 1 */
          RACE_GROUP (ref="White") /* White = 1 */ 
          SMKSTAT2 (ref="1")/* Current every day = 1 */ 
         HYPEV (ref="1") /* yes = 1 */ 
          DIBEV1 (ref="1") /* yes = 1 */ 
          ARX12MO (ref="1") /* yes = 1 */ 
          ARX12_5 (ref="1") /* yes = 1 */
          ARX12_6 (ref="1") /* yes = 1 */ / param=ref;
          
    model ANX_BINARY (event="1") = PAINLB AGE_P  SEX REGION DOINGLWA RACE_GROUP SMKSTAT2 HYPEV DIBEV1 ARX12MO ARX12_5 ARX12_6   / rsquare lackfit ctable pprob=0.5; ; 
    title "Multivariable Logistic Regression: Association Between LBP and Anxiety";
run;

/* For depression */ 
proc logistic data=ILE_2025.SAMADULT_Collapsing;
    class PAINLB (ref="2") /* No LBP = 2 */
          SEX (ref="2") /* Female = 2 */
          REGION (ref="1") /* Northeast = 1 */
          DOINGLWA (ref="1") /* Employed = 1 */
          RACE_GROUP (ref="White") /* White = 1 */ 
          SMKSTAT2 (ref="1")/* Current every day = 1 */ 
          HYPEV (ref="1") /* yes = 1 */ 
          DIBEV1 (ref="1") /* yes = 1 */ 
          ARX12MO (ref="1") /* yes = 1 */ 
          ARX12_5 (ref="1") /* yes = 1 */
          ARX12_6 (ref="1") /* yes = 1 */ / param=ref;
          
    model DEP_BINARY (event="1") = PAINLB AGE_P  SEX REGION DOINGLWA RACE_GROUP SMKSTAT2 HYPEV DIBEV1 ARX12MO ARX12_5 ARX12_6   / rsquare lackfit ctable pprob=0.5; ; 
     title "Multivariable Logistic Regression: Association Between LBP and Depression";
run;

/*MODEL 2: Running model to assesss association between lower back pain and mental health issues
 controling for confounders and including covariates and including an interaction term for employment and race and age */ 
/* For anxity */ 
proc logistic data=ILE_2025.SAMADULT_Collapsing;
    class PAINLB (ref="2") /* No LBP = 2 */
          SEX (ref="2") /* Female = 2 */
          REGION (ref="1") /* Northeast = 1 */
          DOINGLWA (ref="1") /* Employed = 1 */
          RACE_GROUP (ref="White") /* White = 1 */ 
          HYPEV (ref="1") /* yes = 1 */ 
          DIBEV1 (ref="1") /* yes = 1 */ 
          ARX12MO (ref="1") /* yes = 1 */ 
          ARX12_5 (ref="1") /* yes = 1 */
          ARX12_6 (ref="1") /* yes = 1 */ / param=ref;
          
    model ANX_BINARY (event="1") = PAINLB AGE_P  SEX REGION DOINGLWA RACE_GROUP SMKSTAT2 HYPEV DIBEV1 ARX12MO ARX12_5 ARX12_6  PAINLB*DOINGLWA PAINLB*RACE_GROUP   / rsquare lackfit ctable pprob=0.5;; 
    
    
    /* Estimate interaction term effects */
    estimate "Interaction: LBP * With a job, not working" PAINLB*DOINGLWA 1 0 0 0 / exp cl ;
    estimate "Interaction: LBP * Looking for work" PAINLB*DOINGLWA 0 1 0 0 / exp cl ;
    estimate "Interaction: LBP * Working, but not for pay" PAINLB*DOINGLWA 0 0 1 0/ exp cl ;
    estimate "Interaction: LBP * Not working and not looking" PAINLB*DOINGLWA 0 0 0 1 / exp cl ; 
    estimate "Interaction: LBP * Black" PAINLB*RACE_GROUP 0 1 0 0 0/ exp cl ;
    estimate "Interaction: LBP * American Indian/Alaska Native " PAINLB*RACE_GROUP 0 0 1 0 0/ exp cl ;
    estimate "Interaction: LBP * Asian  " PAINLB*RACE_GROUP 0 0 0 1 0 / exp cl ; 
    estimate "Interaction: LBP * Other/multiple  " PAINLB*RACE_GROUP 0 0 0 1 0 / exp cl ; 
   

    title  "Interaction Between LBP with Employment and race on Anxiety";
run;

/* For depression */ 
proc logistic data=ILE_2025.SAMADULT_Collapsing;
    class PAINLB (ref="2") /* No LBP = 2 */
          SEX (ref="2") /* Female = 2 */
          REGION (ref="1") /* Northeast = 1 */
          DOINGLWA (ref="1") /* Employed = 1 */
          RACE_GROUP (ref="White") /* White = 1 */ 
          HYPEV (ref="1") /* yes = 1 */ 
          DIBEV1 (ref="1") /* yes = 1 */ 
          ARX12MO (ref="1") /* yes = 1 */ 
          ARX12_5 (ref="1") /* yes = 1 */
          ARX12_6 (ref="1") /* yes = 1 */ / param=ref;
          
          
    model DEP_BINARY(event="1") = PAINLB AGE_P  SEX REGION DOINGLWA RACE_GROUP SMKSTAT2 HYPEV DIBEV1 ARX12MO ARX12_5 ARX12_6 PAINLB*DOINGLWA PAINLB*RACE_GROUP PAINLB*AGE_P   / rsquare lackfit ctable pprob=0.5;; 
   
/* Estimate interaction term effects */
    estimate "Interaction: LBP * With a job, not working" PAINLB*DOINGLWA 1 0 0 0 / exp cl;
    estimate "Interaction: LBP * Looking for work" PAINLB*DOINGLWA 0 1 0 0 / exp cl;
    estimate "Interaction: LBP * Working, but not for pay" PAINLB*DOINGLWA 0 0 1 0/ exp cl;
    estimate "Interaction: LBP * Not working and not looking" PAINLB*DOINGLWA 0 0 0 1 / exp cl;
    estimate "Interaction: LBP * Black" PAINLB*RACE_GROUP 0 1 0 0 0/ exp cl;
    estimate "Interaction: LBP * American Indian/Alaska Native " PAINLB*RACE_GROUP 0 0 1 0 0/ exp cl;
    estimate "Interaction: LBP * Asian  " PAINLB*RACE_GROUP 0 0 0 1 0 / exp cl; 
    estimate "Interaction: LBP * Other/multiple  " PAINLB*RACE_GROUP 0 0 0 1 0 / exp cl;

   title  "Interaction Between LBP with Employment and race on Depression";
run;

proc reg data=ILE_2025.SAMADULT_Collapsing;
    model AGE_P = SEX REGION DOINGLWA  SMKSTAT2 HYPEV DIBEV1 ARX12MO ARX12_5 ARX12_6 PAINLB / vif tolerance;
    title "Multicollinearity Check using VIF";
run;
