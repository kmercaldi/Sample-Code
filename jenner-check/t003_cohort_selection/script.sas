/*============================================================================================
  jenner-check bundle for kmercaldi/Sample-Code

  01GetCohort.sas normally reads SASDIR.DE1_0_2008_BENE_SAMPLE_1, a SAS-format conversion of
  the CMS 2008 DE-SynPUF synthetic Medicare beneficiary summary file that 00GetData.sas
  downloads from cms.gov. This bundle supplies a small, entirely fabricated stand-in with the
  same columns (DESYNPUF_ID, BENE_BIRTH_DT, BENE_DEATH_DT, BENE_SEX_IDENT_CD, BENE_RACE_CD,
  and the three coverage-months fields) so that the cohort-selection DATA step below -- the
  first DATA step of 01GetCohort.sas, unmodified -- can run standalone. No real CMS or patient
  data is used anywhere in this bundle.
 ============================================================================================*/

data sasdir_de1_0_2008_bene_sample_1;
     length desynpuf_id $16 bene_sex_ident_cd bene_race_cd $1;
     format bene_birth_dt bene_death_dt yymmdd10.;
     input desynpuf_id $ bene_birth_dt : yymmdd10. bene_death_dt : yymmdd10.
           bene_sex_ident_cd $ bene_race_cd $
           bene_hi_cvrage_tot_mons bene_smi_cvrage_tot_mons bene_hmo_cvrage_tot_mons;
     datalines;
0000A 1935-03-14 . 1 1 12 12 0
0000B 1940-11-02 . 2 2 12 12 0
0000C 1930-07-22 2008-09-30 1 1 12 12 0
0000D 1955-01-01 . 1 1 12 12 0
0000E 1938-06-18 . 2 5 12 12 3
0000F 1942-12-25 . 1 3 10 12 0
0000G 1933-05-09 . 2 1 12 6 0
0000H 1928-02-28 . 1 1 12 12 0
0000I 1945-08-15 . 2 2 12 12 0
0000J 1937-04-03 2009-02-14 1 1 12 12 0
;
run;

*============================================================================================
  Assess baseline cohort selection criteria using the 2008 beneficiary data (unmodified from
  01GetCohort.sas, except the SASDIR libref prefix is dropped since the mock data above is a
  plain WORK table)
 ============================================================================================;
data base (keep = desynpuf_id index_dt base_startdt base_stopdt age age_cat
                  gender race qual_age qual_enr qual_ffs qual_death);
     set sasdir_de1_0_2008_bene_sample_1
         (keep = desynpuf_id bene_birth_dt bene_death_dt bene_sex_ident_cd bene_race_cd
                 bene_hi_cvrage_tot_mons bene_smi_cvrage_tot_mons bene_hmo_cvrage_tot_mons);

     * Input data has already been sorted by ID ;
     by desynpuf_id;

     label  age          = "Patient age (in years) as of 1/1/2008"
            age_cat      = "Patient age (in years), categorized"
            gender       = "Gender"
            race         = "Race/ethnicity"
            index_dt     = "Index date"
            base_startdt = "Baseline period start date"
            base_stopdt  = "Baseline period stop date"
            qual_age     = "At least 65 years old as of 1/1/2008"
            qual_enr     = "Continuously enrolled in Medicare Parts A and B from 1/1/2008 to 12/31/2008"
            qual_ffs     = "Enrolled in a fee-for-service (FFS) plan from 1/1/2008 until end of follow-up"
            qual_death   = "Death date on or after 1/1/2009 or not recorded"
            ;
     format age_cat agecat.
            gender gender.
            race race.
            index_dt base_startdt base_stopdt mmddyy10.
            qual_age qual_enr qual_ffs qual_death yesno.
            ;

     * Index date will be 1/1/2009 and baseline period will be 1/1/2008 to 12/31/2010 for
       all patients (not typical of most studies, which usually have a diagnosis, procedure,
       or medication start date as the index date);
     index_dt     = '01jan2009'd;
     base_startdt = intnx('year',index_dt,-1,'s');;
     base_stopdt  = index_dt - 1;

     * Age in years ;
     age = intck('year',bene_birth_dt,'01jan2008'd);

     * Age category ;
     age_cat = sum(1 * (65 <= age < 70),
                   2 * (70 <= age < 75),
                   3 * (75 <= age < 80),
                   4 * (80 <= age));

     * Gender (1 = male, 2 = female);
     if bene_sex_ident_cd in ("1" "2") then gender = input(bene_sex_ident_cd,2.);
     else gender = 9;

     * Race/ethnicity
 --------------------------------------------------------------------------------------------
       CMS SynPUF codes:       Recode to:
         "1" = White             1 = White
         "2" = Black             2 = Black
         "3" = Others            3 = Hispanic
         "5" = Hispanic          4 = Other/Unknown
 --------------------------------------------------------------------------------------------;
     race = sum(1 * (bene_race_cd = "1"),
                2 * (bene_race_cd = "2"),
                3 * (bene_race_cd = "5"),
                9 * (bene_race_cd in (" " "3")));

*--------------------------------------------------------------------------------------------
     STEP 1: Inclusion criteria: Patient age is at least 65 years old as of 1/1/2008
 --------------------------------------------------------------------------------------------;
     qual_age = (age >= 65);

*--------------------------------------------------------------------------------------------
     STEP 2: Inclusion criteria: Assess whether the patient was continuously enrolled in
             Medicare Parts A and B from 1/1/2008 to 12/31/2008
 --------------------------------------------------------------------------------------------;
     * Patient must have 12 months of Part A (represented by variable BENE_HI_CVRAGE_TOT_MONS)
       and 12 months of Part B (represented by BENE_SMI_CVRAGE_TOT_MONS) in 2008 ;
     if qual_age  then qual_enr = (bene_hi_cvrage_tot_mons = 12 and
                                   bene_smi_cvrage_tot_mons = 12);

*--------------------------------------------------------------------------------------------
      STEP 3: Enrolled in a fee-for-service (FFS) plan from 1/1/2008 during baseline
 --------------------------------------------------------------------------------------------;
     * Patient must have 0 months of HMO coverage (BENE_HMO_CVRAGE_TOT_MONS) ;
     if qual_enr then qual_ffs = (bene_hmo_cvrage_tot_mons = 0);

*--------------------------------------------------------------------------------------------
      STEP 4: Death date on or after 1/1/2009 (start of follow-up)
 --------------------------------------------------------------------------------------------;
     if qual_ffs then qual_death = (bene_death_dt >= index_dt or missing(bene_death_dt));

     run;

title 'Baseline cohort selection criteria (jenner-check mock data)';
proc print data=base noobs label;
     var desynpuf_id age age_cat gender race qual_age qual_enr qual_ffs qual_death;
     run;
