/* Simulated cohort-sampling data with the names used by %key_stats_logistic:
   response event, covariates age and trt, sampling weight wt. */
data trial;
  call streaminit(7);
  do i = 1 to 80;
    age = 40 + floor(rand('uniform')*30);
    trt = (rand('uniform') > 0.5);
    p = 1/(1+exp(-(-3 + 0.04*age + 0.8*trt)));
    event = (rand('uniform') < p);
    wt = 1 + floor(rand('uniform')*3);
    output;
  end;
  drop i p;
run;

/* qqindata as built inside the macro: INTERCEPT added, no qqweight variable */
data qqindata;
  set trial;
  INTERCEPT = 1;
run;

/* Before: the macro's statement, WEIGHT qqweight */
title "Before: weight qqweight";
proc surveylogistic data=qqindata NAMELEN=30;
  weight qqweight;
  model event(event="1") = age trt INTERCEPT / noint covb;
run;

/* After: WEIGHT &weight., which resolves to the variable named in weight= */
title "After: weight wt";
proc surveylogistic data=qqindata NAMELEN=30;
  weight wt;
  model event(event="1") = age trt INTERCEPT / noint covb;
run;
