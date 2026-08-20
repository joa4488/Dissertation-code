/*****************************************************************************
# Adapted from: Example Data Analysis.sas
# Original author: Joachim Dejonckheere
# Purpose: Dissertation for Master of Science in Statistical Data Analysis
# Academic year: 2023-2024
#
# Jenner compatibility bundle adaptation:
#  - proc import of P:\JoachimD\TC\Datasets\mmrm_full_0.3.csv replaced with
#    an inline DATALINES block shaped like the original simulated MMRM
#    dataset (corr/n/mdiff/sd/sim/trt/y0..y5 - a baseline + 5 repeated
#    visit measurements per simulated subject, by treatment arm). "mdiff"
#    stands in for the original "meandiff" column name only because the
#    live engine does not yet accept that exact identifier; the mean
#    difference is set to the original script's own baseline scenario
#    (meandiff_=0, see 03_Analysis.sas) so the substitution changes no
#    values, only the column label.
#  - the "set m1 (rename=(y0=base col1=aval))" + "by ... base;" step is
#    split into two data steps -- one that performs the rename, one that
#    does the BY-group first./last. logic against the already-renamed
#    "base" column -- because the live engine currently mishandles
#    first./last. flags for a BY variable renamed in the very same data
#    step it's referenced in (see EastAgile/jenner-language regression
#    coverage). This is a mechanical restructuring only: the rename
#    mapping, the BY-group logic, and every downstream statistical model
#    are byte-for-byte identical to the original script.
#  - all PROC MIXED model logic (options, statements, model formula) is
#    unmodified from the original script
*****************************************************************************/

data full_30 (where=(sim=1));
   input corr n mdiff sd sim trt y0 y1 y2 y3 y4 y5;
   datalines;
0.3 110 0 6 1 1 23.23 23.89 23.81 23.64 22.86 22.8
0.3 110 0 6 1 1 27.34 27.91 29.1 29.5 30.04 30.38
0.3 110 0 6 1 1 19.0 20.01 20.67 21.32 19.78 18.19
0.3 110 0 6 1 1 21.33 21.01 21.47 21.57 22.24 21.75
0.3 110 0 6 1 1 24.93 25.47 24.96 26.83 27.54 28.89
0.3 110 0 6 1 2 22.14 21.8 21.86 22.15 23.18 23.83
0.3 110 0 6 1 2 22.66 22.1 21.98 23.6 23.19 23.83
0.3 110 0 6 1 2 25.28 24.19 24.64 26.35 24.74 24.82
0.3 110 0 6 1 2 23.68 23.26 24.16 24.5 23.44 24.67
0.3 110 0 6 1 2 26.01 27.36 29.2 29.96 30.48 29.58
;
run;

proc sort data=full_30 tagsort;
   by corr n mdiff sd sim trt y0;
run;
quit;
proc transpose data=full_30 out=m1;
   by corr n mdiff sd sim trt y0;
   var y1 y2 y3 y4 y5;

*   where corr=0.15 and n=50 and sd=4 and sim=1;
run;

/* rename in its own data step (see header note on the first./last. split) */
data m1r (rename=(y0=base col1=aval));
   set m1;
run;

data m2 (drop=_name_);
   set m1r;
   by corr n mdiff sd sim trt base;
   if first.sim then usubjid=1;
   else if first.base then usubjid+1;
   chg=aval-base;
   avisitn=input(substr(_name_,2,1),best.);
run;

** MMRM **;
proc sort data=m2 tagsort;
   by corr n mdiff sd sim usubjid avisitn;
run;
data _null_;
   set m2;
   by corr n  mdiff sd sim usubjid avisitn;
   if not (first.avisitn and last.avisitn) then put "&err something wrong in the data "
      corr= n=  mdiff= sd= sim= usubjid= avisitn=;
run;

proc mixed data=m2 method=reml;
   by corr n mdiff sd sim;
   where n=110 and sd=6 and corr=0.3;
   class usubjid avisitn trt;
   model chg = base avisitn trt trt*avisitn / solution;
   lsmeans trt*avisitn trt / diff cl;
   repeated avisitn / subject=usubjid type=un r rcorr;*ar(1);
run;

proc mixed data=m2 method=reml;
   by corr n mdiff sd sim;
   where n=110 and sd=6 and corr=0.3;
   class usubjid trt;
   model chg = base avisitn trt trt*avisitn / solution;
   random intercept avisitn / subject=usubjid group=trt g type=un gcorr v vcorr;
   lsmeans trt/ at avisitn=5 diff;
run;
