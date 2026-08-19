/* Adapted from bkLogistic.sas (StatisticalProject/bankmarketing).
   The shared DATA step (unknown-value filtering + campaignCat/ageCat/
   pdaysCat/yInt derivation), the PROC SURVEYSELECT 70/30 split, and the
   PROC LOGISTIC train/score workflow are all from the source script.
   Two changes for this bundle: INFILE "bank-additional-full.csv" is
   replaced with an inline DATALINES sample so no data file upload is
   needed, and the CLASS/MODEL predictor list is trimmed from the
   original's 9 high-cardinality factors (job/education/month/
   day_of_week/pdaysCat) down to marital/housing/loan/contact/poutcome
   (all low-cardinality) plus age/previous/campaign as continuous terms --
   the original list needs far more rows per parameter than a small,
   reviewable inline sample can provide (with the full class list the
   fit hits real quasi-complete separation on ~22 training rows, the
   same MLE-non-existence problem SAS documents for that condition; the
   technique under test is unchanged, only the model size). */
DATA bankmarketing;
    infile datalines firstobs=2 dlm=';';
    INPUT  age job $ marital $ education $ default $ housing $ loan $ contact $ month $ day_of_week $ duration campaign pdays  previous poutcome $ empVarRate consPriceIdx consConfIdx euribor3m nrEmployed y $
	;
	if education = "unknown" then delete;
	if marital = "unknown" then delete;
	if default = "unknown" then delete;
	if job = "unknown" then delete;
	if housing = "unknown" then delete;
	if loan = "unknown" then delete;

	campaignCat = "  ";
  	IF (campaign<2) THEN campaignCat = "1";
    IF (campaign=2) THEN campaignCat = "2";
    IF (campaign=3) THEN campaignCat = "3";
    IF (campaign>3) THEN campaignCat = ">3";

	ageCat = "     ";
  	IF (age<31) THEN ageCat = "<31";
    IF (age>30) and (age<35) THEN ageCat = "31-34";
    IF (age>34) and (age<40) THEN ageCat = "35-39";
    IF (age>39) and (age<48) THEN ageCat = "40-47";
	IF (age>47) THEN ageCat = ">47";
	pdaysCat = "    ";
  	IF (pdays<4) THEN pdaysCat = "<4";
    IF (pdays>3) and (pdays<7) THEN pdaysCat = "4-6";
    IF (pdays>6) and (pdays<999) THEN pdaysCat = ">7";
    IF (pdays=999) THEN pdaysCat = "999";

    yInt=0;
	IF (y="yes") THEN yInt = 1;
	IF (y="no") THEN yInt = 0;
datalines;
age;job;marital;education;default;housing;loan;contact;month;day_of_week;duration;campaign;pdays;previous;poutcome;emp.var.rate;cons.price.idx;cons.conf.idx;euribor3m;nr.employed;y
56;housemaid;married;basic.4y;no;no;no;telephone;may;mon;261;1;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;no
37;services;married;high.school;no;yes;no;telephone;may;mon;226;1;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;no
40;admin.;married;basic.6y;no;no;no;telephone;may;mon;151;1;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;no
56;services;married;high.school;no;no;yes;telephone;may;mon;307;2;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;no
59;admin.;married;professional.course;no;no;no;telephone;may;mon;139;3;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;no
41;blue-collar;divorced;basic.4y;no;yes;no;telephone;may;mon;1575;1;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;yes
49;entrepreneur;married;university.degree;no;yes;no;telephone;may;mon;1042;1;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;yes
49;technician;married;basic.9y;no;no;no;telephone;may;mon;1467;4;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;yes
42;blue-collar;married;basic.9y;no;yes;yes;telephone;may;mon;673;2;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;yes
39;housemaid;married;basic.9y;no;yes;no;telephone;may;mon;935;3;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;yes
38;blue-collar;single;high.school;no;yes;no;telephone;oct;tue;39;1;999;1;failure;-0.1;93.798;-40.4;4.968;5195.8;no
40;services;married;high.school;no;yes;no;telephone;oct;tue;144;1;999;1;failure;-0.1;93.798;-40.4;4.968;5195.8;yes
36;admin.;married;university.degree;no;yes;no;telephone;nov;wed;449;1;999;1;failure;-0.1;93.2;-42;4.663;5195.8;no
36;admin.;married;high.school;no;yes;no;telephone;nov;wed;114;4;999;1;failure;-0.1;93.2;-42;4.286;5195.8;yes
37;admin.;married;university.degree;no;yes;no;telephone;nov;wed;119;1;6;1;success;-0.1;93.2;-42;4.286;5195.8;no
31;technician;married;professional.course;no;yes;no;cellular;jun;tue;619;2;3;1;success;-1.7;94.055;-39.8;0.723;4991.6;yes
23;unemployed;single;basic.9y;no;yes;no;cellular;oct;thu;238;1;4;1;success;-3.4;92.431;-26.9;0.754;5017.5;yes
39;technician;married;university.degree;no;no;no;cellular;oct;fri;170;1;6;1;success;-3.4;92.431;-26.9;0.739;5017.5;yes
38;entrepreneur;married;professional.course;no;yes;no;cellular;may;mon;583;6;2;4;success;-1.8;93.876;-40;0.682;5008.7;yes
30;student;single;university.degree;no;no;no;cellular;jul;tue;332;2;13;2;failure;-2.9;92.469;-33.6;0.908;5076.2;yes
39;blue-collar;married;basic.9y;no;yes;no;cellular;may;tue;253;1;12;1;success;-1.8;92.893;-46.2;1.344;5099.1;no
24;technician;single;professional.course;no;yes;no;telephone;may;mon;380;1;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;no
25;services;single;high.school;no;yes;no;telephone;may;mon;50;1;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;no
25;services;single;high.school;no;yes;no;telephone;may;mon;222;2;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;no
59;admin.;married;professional.course;no;no;no;telephone;may;mon;139;3;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;no
33;technician;married;basic.9y;no;yes;no;cellular;jul;wed;209;3;999;0;nonexistent;1.4;93.918;-42.7;4.962;5228.1;no
45;management;married;university.degree;no;no;no;cellular;aug;thu;334;1;999;0;nonexistent;1.4;93.444;-36.1;4.965;5228.1;no
29;admin.;single;university.degree;no;yes;no;cellular;may;wed;97;2;999;0;nonexistent;-1.8;92.893;-46.2;1.313;5099.1;no
50;retired;married;basic.4y;no;no;no;cellular;nov;fri;145;2;999;0;nonexistent;-0.1;93.2;-42;4.153;5195.8;no
57;services;married;high.school;unknown;no;no;telephone;may;mon;149;1;999;0;nonexistent;1.1;93.994;-36.4;4.857;5191;no
;
RUN;

Proc Surveyselect data=bankmarketing seed=7 out=bankmarketingSplit samprate=.7 outall;
Run;

Data bktraining bkvalidation;
Set bankmarketingSplit;
if selected = 1 then output bktraining;
else output bkvalidation;
Run;

proc logistic Data = bktraining ;
      class marital housing loan contact poutcome /PARAM=effect ;
      model y(event='yes')= age marital housing loan contact previous
       campaign poutcome/ ctable link=logit
       RIDGING=ABSOLUTE outroc=roc;
      output out=pred p=phat lower=lcl upper=ucl;
	  score data=bkvalidation out = Logit_File outroc=vroc;
run;
