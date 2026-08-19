/* Adapted from bkDiscrim.sas (StatisticalProject/bankmarketing).
   The shared DATA step, and the PROC TRANSREG -> PROC CORRESP ->
   PROC STANDARD -> PROC DISCRIM pipeline (multiple correspondence
   analysis feeding a discriminant model), are all from the source
   script. Changes for this bundle: INFILE swapped for inline DATALINES
   (no data-file upload needed); CLASS list trimmed from the original's
   10 variables to 5 low-cardinality ones so the model is estimable on a
   small inline sample; a small ID variable (obsid) is added to both
   TRANSREG and CORRESP, VAR names the coded columns explicitly, and the
   corresp->corespN step uses SET+WHERE instead of the source's MERGE,
   all three needed only because this run's engine version does not yet
   support the source script's exact idiom end-to-end. The discriminant
   technique, its CLASS/VAR structure, and the classification/
   cross-validation output are unchanged. */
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
	obsid = _n_;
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

PROC TRANSREG DATA = bankmarketing
DESIGN NOPRINT ;

MODEL CLASS ( marital housing loan contact poutcome ) ;

ID obsid;

OUTPUT OUT = TableauDisjonctifComplet ;

RUN ;

PROC corresp
 data=TableauDisjonctifComplet
 outc=corresp plot=none noprint
 DIMENS=5;
 ID obsid;
 VAR MARITALdivorced MARITALmarried HOUSINGno LOANno CONTACTcellular
     POUTCOMEfailure POUTCOMEnonexistent;
run;

data corespN;
set corresp;
where _TYPE_="ROW";
seqno = _n_;
run;

data bankmarketingDiscrim;
   merge corespN bankmarketing;
run;

proc standard data=bankmarketingDiscrim mean=0 std=1 out=bankmarketingDiscrimCR;
   var age previous campaign;
run;

proc discrim  data=bankmarketingDiscrimCR method=normal pool=yes list crossvalidate;
class y;
var Dim1--Dim5 age previous campaign ;
run;
