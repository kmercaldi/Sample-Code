/* cap input rows for the captured run */
options obs=100;

/* Sample-Code's Autoexec.sas includes Formats.sas before the pipeline scripts run;
   this bundle only needs the formats 01GetCohort.sas's cohort-selection step applies. */
proc format;
     value agecat 1 = "65-69"
                  2 = "70-74"
                  3 = "75-79"
                  4 = ">=80"
                  ;
     value gender 1 = "Male"
                  2 = "Female"
                  9 = "Unknown"
                  ;
     value race 1 = "White"
                2 = "Black"
                3 = "Hispanic"
                9 = "Other/Unknown"
                ;
     value yesno 1 = "Yes"
                 0 = "No"
                 9 = "Unknown"
                 ;
     run;
