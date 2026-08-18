/*============================================================================================
  jenner-check bundle for kmercaldi/Sample-Code

  03Tables.sas drives %DESCSTATS through the %RUNSTATS wrapper against SASDIR.PATVARS, the
  patient-level analytic file 02MkVars.sas builds from CMS claims data. This bundle calls
  %DESCSTATS directly -- unmodified, straight out of Macros.sas -- against a small, entirely
  fabricated analytic table with the same shape (age, age_cat, gender, status) so both of its
  code paths run: CONTINUOUS (age -> mean/SD, median/range) and CATEGORICAL (gender -> n (%)
  per category, via the study GENDER. format). No real patient data is used.
 ============================================================================================*/

data patvars;
     length gender 8;
     format gender gender.;
     input age gender status;
     datalines;
71 1 0
68 2 1
78 1 0
70 2 0
66 1 1
75 2 0
80 1 1
71 1 0
69 2 0
74 1 0
;
run;

* Column definition: all patients (matches 03Tables.sas's ALLPT=1 pattern for table 2) ;
data patvars;
     set patvars;
     allpt = 1;
     run;

* CONTINUOUS row: age -> mean (SD) and median (range), unmodified %DESCSTATS call ;
%descstats(data   = patvars,
           colnum = 1,
           coldef = allpt=1,
           collbl = All Patients,
           rownum = 1,
           rowvar = age,
           rowlbl = Age (years)
           );

* CATEGORICAL row: gender -> n (%) per category, unmodified %DESCSTATS call ;
%descstats(data   = patvars,
           colnum = 1,
           coldef = allpt=1,
           collbl = All Patients,
           rownum = 2,
           rowvar = gender,
           rowlbl = Gender
           );

title 'Age (continuous) descriptive statistics row, via %DESCSTATS';
proc print data=col1row1 noobs label;
     run;

title 'Gender (categorical) descriptive statistics rows, via %DESCSTATS';
proc print data=col1row2 noobs label;
     run;
