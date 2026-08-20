/*****************************************************************************
# Adapted from: 02_Simulation Data Checks.sas (the %simcheck macro, meandiff_=0 case)
# Original author: Joachim Dejonckheere
# Purpose: Dissertation for Master of Science in Statistical Data Analysis
# Academic year: 2023-2024
#
# Jenner compatibility bundle adaptation:
#  - proc import of P:\JoachimD\TC\Datasets\mmrm_full_0.csv replaced with an
#    inline DATALINES block shaped like the original simulated dataset
#    (corr/n/mdiff/sd/trt/sim/y0..y5 - a baseline + 5 repeated visit
#    measurements per simulated subject, across corr/n/sd scenarios).
#    "mdiff" stands in for the original "meandiff" column name only because
#    the live engine does not yet accept that exact identifier; the value
#    is fixed at 0, matching the macro's own meandiff_=0 branch.
#  - %macro simcheck/%mend wrapper and the %simcheck(...) invocations for
#    the other meandiff scenarios are inlined/dropped since this bundle
#    exercises the single meandiff_=0 case; the macro BODY (proc sort,
#    the two proc means summarizations, and the assumption-check data
#    step) is unmodified from the original script
#  - the commented-out proc export and the commented-out spaghetti-plot
#    section at the end of the original file are dropped (they were
#    already inactive in the source)
#  - the sample mean/std across only 4 simulated subjects per scenario
#    naturally diverges a bit from the nominal sd=6 fed into the DATALINES,
#    so the assumption-check DATA step's own "ERROR: check the assumptions"
#    branch fires for all 4 scenarios below -- this is the script's own
#    designed sanity check working exactly as the original author wrote it,
#    not a Jenner defect
*****************************************************************************/

data full (drop=trt2);
   input corr n mdiff sd trt2 sim y0 y1 y2 y3 y4 y5;
   trt = trt2;
   datalines;
0.15 50 0 6 0 1 20.33 20.81 21.9 21.49 20.26 20.29
0.15 50 0 6 0 1 25.43 26.63 25.51 24.32 25.13 25.7
0.15 50 0 6 0 1 28.6 29.68 29.68 29.51 32.18 31.99
0.15 50 0 6 0 1 21.65 20.61 20.81 21.06 20.82 20.86
0.15 50 0 6 0 2 24.82 25.61 26.81 27.12 25.43 26.23
0.15 50 0 6 0 2 19.74 19.67 18.3 18.4 17.72 18.03
0.15 50 0 6 0 2 33.9 33.95 34.89 33.67 33.48 34.24
0.15 50 0 6 0 2 23.72 24.19 24.39 23.48 24.14 23.43
0.15 50 0 6 1 1 29.62 29.51 30.6 31.0 32.35 32.15
0.15 50 0 6 1 1 27.0 27.28 28.94 29.96 30.5 30.12
0.15 50 0 6 1 1 26.3 27.17 29.21 29.23 30.18 31.09
0.15 50 0 6 1 1 24.85 25.46 26.04 25.84 25.23 25.23
0.15 50 0 6 1 2 25.77 27.68 29.06 30.51 31.69 32.79
0.15 50 0 6 1 2 24.55 25.72 27.89 27.96 27.67 30.03
0.15 50 0 6 1 2 24.73 26.1 27.37 26.63 29.46 31.64
0.15 50 0 6 1 2 24.53 25.68 26.21 25.73 26.02 26.79
0.3 50 0 6 0 1 27.35 28.16 28.32 29.77 29.11 30.0
0.3 50 0 6 0 1 27.34 27.15 25.46 24.65 24.99 25.62
0.3 50 0 6 0 1 28.64 27.74 27.84 28.59 28.53 26.26
0.3 50 0 6 0 1 26.42 28.83 29.93 29.11 28.8 29.12
0.3 50 0 6 0 2 31.47 32.19 32.4 34.06 34.08 36.04
0.3 50 0 6 0 2 21.94 21.57 22.39 23.91 24.66 25.06
0.3 50 0 6 0 2 18.54 17.93 17.42 16.99 17.68 17.44
0.3 50 0 6 0 2 26.36 26.54 26.31 26.53 27.06 28.02
0.3 50 0 6 1 1 22.57 22.74 21.78 23.78 25.63 25.85
0.3 50 0 6 1 1 22.56 21.72 22.29 22.9 25.48 26.13
0.3 50 0 6 1 1 21.67 19.63 21.44 22.03 20.82 21.4
0.3 50 0 6 1 1 19.17 23.05 24.57 25.54 25.76 24.02
0.3 50 0 6 1 2 23.62 22.47 23.47 21.73 21.22 22.84
0.3 50 0 6 1 2 28.93 28.15 27.02 28.3 29.55 28.96
0.3 50 0 6 1 2 21.92 21.63 20.84 20.56 22.21 23.3
0.3 50 0 6 1 2 30.17 30.48 30.74 30.16 30.44 29.53
;
run;

proc sort data=full;
   by corr n mdiff sd trt sim;
run;
proc means data=full noprint;
   by corr n mdiff sd trt sim;
   var y0 y1 y2 y3 y4 y5;
   output out=summary1 n=n0 n1 n2 n3 n4 n5
      mean=mean0 mean1 mean2 mean3 mean4 mean5
      std= std0 std1 std2 std3 std4 std5;
run;
proc means data=summary1 noprint;
   by corr n mdiff sd trt;
   var mean0 mean1 mean2 mean3 mean4 mean5 std0 std1 std2 std3 std4 std5;
   output out=Summary2 n=n0 n1 n2 n3 n4 n5
      mean=mmean0 mmean1 mmean2 mmean3 mmean4 mmean5 mstd0 mstd1 mstd2 mstd3 mstd4 mstd5;
run;
data summary3 (drop=_type_ _freq_ n0 n1 n2 n3 n4 n5);
   set summary2;
   label mmean0='Mean mean baseline' mmean1='Mean mean T1' mmean2='Mean mean T2' mmean3='Mean mean T3'
    mmean4='Mean mean T4' mmean5='Mean mean T5'
         mstd0='Mean STD baseline' mstd1='Mean STD T1' mstd2='Mean STD T2' mstd3='Mean STD T3'
    mstd4='Mean STD T4' mstd5='Mean STD T5'    ;
   format mmean0 mmean1 mmean2 mmean3 mmean4 mmean5 mstd0 mstd1 mstd2 mstd3 mstd4 mstd5 6.1;
   if abs(sd-round(mstd0)) gt 0.05 or abs(sd-round(mstd1)) gt 0.05 or abs(sd-round(mstd2)) gt 0.05 or abs(sd-round(mstd3)) gt 0.05
      or abs(sd-round(mstd4)) gt 0.05 or abs(sd-round(mstd5)) gt 0.05
      then put 'ERROR: check the assumptions ' corr= n= mdiff= sd= trt=;
run;

proc print data=summary3 label;
run;
