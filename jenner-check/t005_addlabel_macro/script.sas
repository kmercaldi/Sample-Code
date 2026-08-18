/*============================================================================================
  jenner-check bundle for kmercaldi/Sample-Code

  03Tables.sas calls %ADDLABEL after %RUNSTATS to insert a descriptive row label ahead of the
  individual CCI-condition rows in Table 3 ("CCI conditions, n (%)") and again for Table 4
  ("CCI conditions*"). This bundle calls %ADDLABEL directly, unmodified from Macros.sas,
  against a small fabricated table with the rownum/statnum/rowlabel/col1 shape a %RUNSTATS
  table has (STATNUM is numeric, using SAS's special missing value .L the same way %DESCSTATS
  itself does for a row's label line) -- row 3 stands in for the CCI-conditions block that
  needs an inserted header label ahead of its individual condition rows.
 ============================================================================================*/

data t03;
     length rowlabel col1 $ 40;
     infile datalines dlm='|' dsd truncover;
     input rownum statnum rowlabel :$40. col1 :$20.;
     datalines;
1|.L|Age (years)|_
1|1|Mean (SD)|72.2 (4.5)
2|.L|Gender, n (%)|_
2|1|Male|6 (60%)
2|2|Female|4 (40%)
3|1|Myocardial infarction|2 (20%)
3|2|Congestive heart failure|3 (30%)
3|3|Peripheral vascular disease|1 (10%)
;
run;

* Insert a header row ahead of row 3's individual CCI conditions, unmodified %ADDLABEL call
  in the same style as 03Tables.sas's own %addlabel(data=sasdir.t03, rownum=3, ...) usage ;
%addlabel(data=t03, rownum=3, label=%bquote(CCI conditions, n));

title 'Table 3 stand-in after %ADDLABEL inserts the CCI-conditions header row';
proc print data=t03 noobs label;
     run;
