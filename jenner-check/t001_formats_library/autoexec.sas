/* cap input rows for the captured run */
options obs=100;

/* Sample-Code's Autoexec.sas assigns SASDIR to a directory and includes
   Formats.sas, which does PROC FORMAT LIBRARY=sasdir. SAS's format search
   (FMTSEARCH=) is resolved by libref NAME, not physical path, and its
   default is (WORK LIBRARY) -- a libref named SASDIR is never on that list
   automatically, no matter what it points to. Add it explicitly so the
   formats Formats.sas builds are actually found when applied below,
   matching what the repo's real SAS session would need too. */
libname sasdir (work);
options fmtsearch=(sasdir work);
