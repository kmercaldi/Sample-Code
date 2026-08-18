/*============================================================================================
  jenner-check bundle for kmercaldi/Sample-Code

  02MkVars.sas normally downloads a SAS program (ICD9_E_Charlson.sas.txt, published by
  the Manitoba Centre for Health Policy) that defines %LET statements for DC1-DC17 (ICD-9
  code prefixes), DIS1-DIS17 (condition abbreviations) and LBL1-LBL17 (condition labels) --
  the 17 conditions of the Charlson Comorbidity Index per Quan et al. 2005. This bundle
  supplies those same 17 macro variables directly (values drawn from the published Quan
  et al. CCI algorithm, the same source the repo's own %include would have pulled) so that
  the repo's own %CCIFLAGS, %CCIWTS and %CCILBLS macros -- unmodified, straight out of
  Macros.sas -- can run against a small ICD-9 dictionary sample without a live download.
 ============================================================================================*/

%let dc1=410,412;                 %let dis1=mi;      %let lbl1=Myocardial infarction;
%let dc2=39891,4025,4029,4280,4281,42820,42821,42822,42823,42830,42831,42832,42833,42840,42841,42842,42843,4289;
                                   %let dis2=chf;     %let lbl2=Congestive heart failure;
%let dc3=4439,441,7854;           %let dis3=pvd;      %let lbl3=Peripheral vascular disease;
%let dc4=430,431,432,433,434,435,436,437,438;
                                   %let dis4=cevd;     %let lbl4=Cerebrovascular disease;
%let dc5=290;                     %let dis5=dementia; %let lbl5=Dementia;
%let dc6=4168,4169,490,491,492,493,494,495,496,500,501,502,503,504,505,5064,5081,5088;
                                   %let dis6=copd;     %let lbl6=Chronic pulmonary disease;
%let dc7=7100,7101,7102,7103,7104,7140,7141,7142,725;
                                   %let dis7=rheumd;   %let lbl7=Rheumatic disease;
%let dc8=531,532,533,534;         %let dis8=pud;       %let lbl8=Peptic ulcer disease;
%let dc9=5712,5714,5715,5716;     %let dis9=mildld;    %let lbl9=Mild liver disease;
%let dc10=2500,2501,2502,2503;    %let dis10=diab_nc;  %let lbl10=Diabetes without chronic complication;
%let dc11=2504,2505,2506,2507;    %let dis11=diab_c;   %let lbl11=Diabetes with chronic complication;
%let dc12=342,343,3440,3441,3442,3443,3444,3445,3446,3449;
                                   %let dis12=hp;       %let lbl12=Hemiplegia or paraplegia;
%let dc13=582,5830,5831,5832,5834,5836,5837,585,586,588;
                                   %let dis13=rd;       %let lbl13=Renal disease;
%let dc14=14,15,16,17,18,170,171,172,174,175,176,179,18,190,191,193,194,1950,1951,1952,1953,1954,1955,1956,1957,1958,1959,20,201,202,203;
                                   %let dis14=cancer;   %let lbl14=Any malignancy;
%let dc15=4560,4561,4562,5722,5723,5724,5728,5734,5735,5736,5737,5738;
                                   %let dis15=msld;     %let lbl15=Moderate or severe liver disease;
%let dc16=196,197,198,199;        %let dis16=mets;     %let lbl16=Metastatic solid tumor;
%let dc17=42,43,44;                %let dis17=hiv;      %let lbl17=HIV/AIDS;


* Small ICD-9 code dictionary sample (a handful of real Quan-CCI-relevant codes plus a few
  unrelated ones), standing in for SASDIR.ICD9DX which 00GetData.sas normally builds from
  the CMS ICD-9-CM code dictionary download ;
data icd9dx;
     length code $5 desc $40;
     input code $ desc & $40.;
     datalines;
41011 AMI anterolateral episode
4280  CHF unspecified
4439  Peripheral vascular disease NOS
4359  Transient cerebral ischemia NOS
25000 Diabetes mellitus type II
25040 Diabetes w renal manifest type I
1961  Malig neopl bronchus/lung
4660  Acute bronchitis
07070 Hepatitis C without hepatic coma
;
run;

* Flag CCI conditions in the ICD-9 dictionary sample using the repo's own %CCIFLAGS macro,
  unmodified from Macros.sas ;
data cci_codes;
     set icd9dx;
     %cciflags(icdvar=code)
     format flag_: yesno.;
     array cci_flags flag_:;
     if sum(of cci_flags{*});
     run;

* Assign condition weights using the repo's own %CCIWTS macro, unmodified ;
%cciwts;

%put NOTE: CCI condition weights (wt1-wt17): ;
%do i = 1 %to 17;
    %put wt&i = &&wt&i;
%end;

proc print data=cci_codes noobs label;
     var code desc flag_mi flag_chf flag_pvd flag_cancer flag_mets flag_hiv;
     run;
