/*****************************************************************************
# Adapted from: 04_Operating Characteristics.sas
# Original author: Joachim Dejonckheere
# Purpose: Dissertation for Master of Science in Statistical Data Analysis
# Academic year: 2023-2024
#
# Jenner compatibility bundle adaptation:
#  - the %conc macro's proc import / 20-dataset libname "in" collection step
#    (which reads PROC MIXED's own per-scenario ODS OUTPUT datasets from a
#    prior modeling run) is replaced by two small inline DATALINES blocks,
#    power0 and cs, shaped exactly like the datasets %conc would have built
#    (model/misdata/corr/mdiff/sd/sim/endpoint/estimate/probt and
#    model/misdata/corr/mdiff/sd/sim/reason/pdg/pdh respectively) -- this
#    lets the script's own downstream merge/precision logic run against
#    representative data without needing a full PROC MIXED run upstream.
#  - "meandiff" renamed to "mdiff" throughout, same substitution as the
#    other bundles in this PR (see t001's script.sas header for why)
#  - the two mock DATALINES blocks assign the constant character columns
#    (endpoint, reason) via a plain assignment statement after INPUT rather
#    than reading them inline with an "&" ampersand-format modifier, purely
#    because this bundle's synthesized rows use single-space delimiters
#    throughout; this is a mechanical data-generation choice, not a change
#    to the original script's own logic
#  - everything from "** Merge convergence status with Power dataset **"
#    through the first %prec(...) invocation loop and its "data emp_ci;"
#    consolidation step is unmodified from the original script; the second
#    ph1-based precision block (duplicate logic, different WHERE filter)
#    and the proc export to .xls are dropped to keep the bundle focused
*****************************************************************************/

data power0;
   length model misdata endpoint $200;
   input model $ misdata $ corr n mdiff sd sim avisitn estimate probt;
   endpoint = 'M18 Treatment Effect';
   datalines;
mmrm_un full 0.15 50 0.3 6 1 5 1.575 0.0545
mmrm_un full 0.15 50 0.3 6 2 5 2.969 0.0753
mmrm_un full 0.15 50 0.3 6 3 5 2.471 0.1155
mmrm_un full 0.15 50 0.3 6 4 5 1.261 0.2056
mmrm_un full 0.15 50 0.15 6 1 5 -2.237 0.1473
mmrm_un full 0.15 50 0.15 6 2 5 0.349 0.1271
mmrm_un full 0.15 50 0.15 6 3 5 0.406 0.2707
mmrm_un full 0.15 50 0.15 6 4 5 0.516 0.1128
mmrm_un mcar 0.15 50 0.3 6 1 5 0.667 0.0465
mmrm_un mcar 0.15 50 0.3 6 2 5 3.869 0.1985
mmrm_un mcar 0.15 50 0.3 6 3 5 3.202 0.2841
mmrm_un mcar 0.15 50 0.3 6 4 5 1.296 0.1591
mmrm_un mcar 0.15 50 0.15 6 1 5 1.459 0.1214
mmrm_un mcar 0.15 50 0.15 6 2 5 -0.468 0.0816
mmrm_un mcar 0.15 50 0.15 6 3 5 2.211 0.2969
mmrm_un mcar 0.15 50 0.15 6 4 5 1.248 0.1608
mmrm_ar full 0.15 50 0.3 6 1 5 -0.73 0.182
mmrm_ar full 0.15 50 0.3 6 2 5 3.16 0.293
mmrm_ar full 0.15 50 0.3 6 3 5 1.746 0.2763
mmrm_ar full 0.15 50 0.3 6 4 5 3.216 0.0491
mmrm_ar full 0.15 50 0.15 6 1 5 1.724 0.2949
mmrm_ar full 0.15 50 0.15 6 2 5 -0.749 0.2832
mmrm_ar full 0.15 50 0.15 6 3 5 0.98 0.008
mmrm_ar full 0.15 50 0.15 6 4 5 0.852 0.1426
mmrm_ar mcar 0.15 50 0.3 6 1 5 2.662 0.1282
mmrm_ar mcar 0.15 50 0.3 6 2 5 1.841 0.0267
mmrm_ar mcar 0.15 50 0.3 6 3 5 2.341 0.0996
mmrm_ar mcar 0.15 50 0.3 6 4 5 2.549 0.1575
mmrm_ar mcar 0.15 50 0.15 6 1 5 2.003 0.0176
mmrm_ar mcar 0.15 50 0.15 6 2 5 3.714 0.0642
mmrm_ar mcar 0.15 50 0.15 6 3 5 1.127 0.2294
mmrm_ar mcar 0.15 50 0.15 6 4 5 2.724 0.1068
slope full 0.15 50 0.3 6 1 5 1.252 0.0401
slope full 0.15 50 0.3 6 2 5 -0.789 0.2593
slope full 0.15 50 0.3 6 3 5 0.384 0.1828
slope full 0.15 50 0.3 6 4 5 0.942 0.1231
slope full 0.15 50 0.15 6 1 5 1.887 0.0531
slope full 0.15 50 0.15 6 2 5 1.676 0.0541
slope full 0.15 50 0.15 6 3 5 1.825 0.1687
slope full 0.15 50 0.15 6 4 5 2.011 0.2314
slope mcar 0.15 50 0.3 6 1 5 3.261 0.036
slope mcar 0.15 50 0.3 6 2 5 -0.371 0.2469
slope mcar 0.15 50 0.3 6 3 5 2.628 0.087
slope mcar 0.15 50 0.3 6 4 5 2.935 0.1761
slope mcar 0.15 50 0.15 6 1 5 2.201 0.1203
slope mcar 0.15 50 0.15 6 2 5 1.509 0.2469
slope mcar 0.15 50 0.15 6 3 5 -0.051 0.1119
slope mcar 0.15 50 0.15 6 4 5 2.116 0.0287
;
run;

data cs;
   length model misdata reason $200;
   input model $ misdata $ corr n mdiff sd sim pdg pdh;
   reason = 'Converged';
   datalines;
mmrm_un full 0.15 50 0.3 6 1 0 0
mmrm_un full 0.15 50 0.3 6 2 0 0
mmrm_un full 0.15 50 0.3 6 3 0 0
mmrm_un full 0.15 50 0.3 6 4 0 0
mmrm_un full 0.15 50 0.15 6 1 0 0
mmrm_un full 0.15 50 0.15 6 2 0 0
mmrm_un full 0.15 50 0.15 6 3 0 0
mmrm_un full 0.15 50 0.15 6 4 0 0
mmrm_un mcar 0.15 50 0.3 6 1 0 0
mmrm_un mcar 0.15 50 0.3 6 2 0 0
mmrm_un mcar 0.15 50 0.3 6 3 0 0
mmrm_un mcar 0.15 50 0.3 6 4 0 0
mmrm_un mcar 0.15 50 0.15 6 1 0 0
mmrm_un mcar 0.15 50 0.15 6 2 0 0
mmrm_un mcar 0.15 50 0.15 6 3 0 0
mmrm_un mcar 0.15 50 0.15 6 4 0 0
mmrm_ar full 0.15 50 0.3 6 1 0 0
mmrm_ar full 0.15 50 0.3 6 2 0 0
mmrm_ar full 0.15 50 0.3 6 3 0 0
mmrm_ar full 0.15 50 0.3 6 4 0 0
mmrm_ar full 0.15 50 0.15 6 1 0 0
mmrm_ar full 0.15 50 0.15 6 2 0 0
mmrm_ar full 0.15 50 0.15 6 3 0 0
mmrm_ar full 0.15 50 0.15 6 4 0 0
mmrm_ar mcar 0.15 50 0.3 6 1 0 0
mmrm_ar mcar 0.15 50 0.3 6 2 0 0
mmrm_ar mcar 0.15 50 0.3 6 3 0 0
mmrm_ar mcar 0.15 50 0.3 6 4 0 0
mmrm_ar mcar 0.15 50 0.15 6 1 0 0
mmrm_ar mcar 0.15 50 0.15 6 2 0 0
mmrm_ar mcar 0.15 50 0.15 6 3 0 0
mmrm_ar mcar 0.15 50 0.15 6 4 0 0
slope full 0.15 50 0.3 6 1 0 0
slope full 0.15 50 0.3 6 2 0 0
slope full 0.15 50 0.3 6 3 0 0
slope full 0.15 50 0.3 6 4 0 0
slope full 0.15 50 0.15 6 1 0 0
slope full 0.15 50 0.15 6 2 0 0
slope full 0.15 50 0.15 6 3 0 0
slope full 0.15 50 0.15 6 4 0 0
slope mcar 0.15 50 0.3 6 1 0 0
slope mcar 0.15 50 0.3 6 2 0 0
slope mcar 0.15 50 0.3 6 3 0 0
slope mcar 0.15 50 0.3 6 4 0 0
slope mcar 0.15 50 0.15 6 1 0 0
slope mcar 0.15 50 0.15 6 2 0 0
slope mcar 0.15 50 0.15 6 3 0 0
slope mcar 0.15 50 0.15 6 4 0 0
;
run;

** Merge convergence status with Power dataset **;
proc sort data= power0 tagsort;
	by model misdata corr n mdiff sd sim;
run;
proc sort data= cs tagsort;
	by model misdata corr n mdiff sd sim;
run;
data power_Per_Sim power1 (where=(endpoint='M18 Treatment Effect'));
	merge power0 cs (drop=pdg pdh);
	by model misdata corr n mdiff sd sim;
   if mdiff ne 0 and endpoint='M18 Treatment Effect' then bias=100*(estimate-(mdiff*8))/(mdiff*8);
run;


** Precision: Derive the empirical CI **;
data prec1;
   set power_Per_Sim;
   where endpoint='M18 Treatment Effect' and model ne 'mmrm_un' and mdiff gt 0;
   corrc=put(corr,4.2);
   mdiffc=put(mdiff,4.2);
run;

%macro prec (by_=, nr_=);
proc sort data=prec1 tagsort;
	by &by_;
proc univariate data=prec1 noprint;
	by &by_;
   var bias estimate;
   output out=emp_ci_a n=nsim1 nsim2 mean=bias_mean diff_mean std=bias_std diff_std median=bias_median diff_median
      pctlpts=2.5 5 95 97.5 pctlpre=bias_p diff_p ;
run;
proc means data=prec1 noprint;
	by &by_;
   var bias estimate;
   output out=emp_ci_b n=nsim1 nsim2 stderr=bias_se diff_se lclm=lclm_bias lclm_diff uclm=uclm_bias uclm_diff;
run;
data emp_ci&nr_ ;
   merge emp_ci_a emp_ci_b;
	by &by_;
   width = diff_p97_5 - diff_p2_5;
run;
%mend prec;
%prec (by_= model, nr_=1);
%prec (by_= misdata model, nr_=2);
%prec (by_= model n, nr_=3);

data emp_ci;
   length level $40 var $200;
   set emp_ci1-emp_ci3;
   prob=put(width,6.2)||" ("||put(diff_p2_5,6.2)||"; "||put(diff_p97_5,6.2)||')';
   prob_bias=put(bias_mean,6.2)||" ("||put(lclm_bias,6.2)||"; "||put(uclm_bias,6.2)||')';

   if model ne '' then do;
      if model=:'mmrm_un' then leveln=0;
      if model=:'mmrm_ar' then leveln=1000;
      if model=:'slope' then leveln=2000;
   end;
   if misdata ne '' then do;
      if misdata=:'full' then leveln=sum(leveln,0);
      if misdata=:'mcar' then leveln=sum(leveln,10000);
      if misdata=:'mar' then leveln=sum(leveln,20000);
      if misdata=:'mnar' then leveln=sum(leveln,30000);
   end;
   if model ne '' and misdata ne '' then do; varn=7; var='Missingness * Model'; level=strip(misdata)||' * '||strip(model); end;
   else if model ne '' and n ne . then do; varn=7; var='Model * Sample Size'; level=strip(model)||' * '||strip(put(n,best.));
      leveln=input(n,best.);
      if level=:'mmrm_ar' then leveln=leveln+1000;
      if level=:'slope' then leveln=leveln+2000;
   end;
   else if model ne '' and corr ne . then do; varn=7; var='Model * Autocorrelation'; level=strip(model)||' * '||put(corr,best.); end;
   else if model ne '' and sd ne . then do;  varn=7; var='Model * Standard Deviation'; level=strip(model)||' * '||strip(put(sd,best.)); end;
   else if model ne '' and mdiff ne . then do; varn=8; var='Model * Treatment Effect'; level=strip(model)||' * '||strip(put(mdiff,best.)); end;
   else if model ne '' then do; varn=5; var='Model'; level=upcase(model); end;
   else if misdata ne '' and n ne . then do; varn=7; var='Missingness * Sample Size'; level=strip(misdata)||' * '||strip(put(n,best.));
      leveln=input(n,best.);
      if level=:'ma' then leveln=leveln+2000;
      if level=:'mc' then leveln=leveln+1000;
      if level=:'mn' then leveln=leveln+3000;
   end;
   else if misdata ne '' and corr ne . then do; varn=7; var='Missingness * Autocorrelation'; level=strip(misdata)||' * '||put(corr,best.); end;
   else if misdata ne '' and sd ne . then do; varn=7; var='Missingness * Standard Deviation'; level=strip(misdata)||' * '||strip(put(sd,best.)); end;
   else if misdata ne '' and mdiff ne . then do; varn=7; var='Missingness * Treatment Effect'; level=strip(misdata)||' * '||strip(put(mdiff,best.)); end;
   else if misdata ne '' then do; varn=7; var='Missingness'; level=strip(misdata); end;
   else put "error: add source " ;
   level=compbl(upcase(level));
run;

proc sort data=emp_ci;
   by varn var leveln level;
run;

proc print data=emp_ci label;
   var model misdata var level bias_mean width prob;
run;
