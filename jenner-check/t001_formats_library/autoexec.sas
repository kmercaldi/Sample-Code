/* cap input rows for the captured run */
options obs=100;

/* Sample-Code's Autoexec.sas assigns SASDIR to a physical path equal to the
   WORK directory (%let sasdir = %qsysfunc(getoption(work)); libname sasdir
   "&sasdir";), so PROC FORMAT LIBRARY=sasdir writes to WORK.FORMATS and the
   formats are found on the default search path. Mirror that exactly here
   rather than aliasing sasdir to WORK, which creates a different catalog
   that the format search would not pick up. */
libname sasdir "%sysfunc(pathname(work))";
