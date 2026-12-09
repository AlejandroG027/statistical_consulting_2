* libname to call dataset;
libname STAT466 '/home/u64036344/STAT466P2';  *CHANGE THIS TO YOUR ADDRESS;

* --- DATA CLEANING ---;
data df;
    set STAT466.ibabystat466;
    if m12SR < 2 then m12SR_bin = 1;
    else if m12SR >= 2 then m12SR_bin = 0;
    if m9introsolid_fed < 3 then m9introsolid_fed3 = "TSF";
    else if m9introsolid_fed = 3 then m9introsolid_fed3 = "MIX";
    else if m9introsolid_fed > 3 then m9introsolid_fed3 = "BLW";
run;

proc print data = df;
run;





* --- VISUALIZATIONS (MAIN VARS) ---;

* bar plot of Satiety Response;
proc format;
    value satfmt
        0 = "Medium/High Satiety"
        1 = "Low Satiety";
run;

proc sgplot data = df noautolegend;
format m12SR_bin satfmt.;
styleattrs datacolors = (cx154734 cxEAAA00);
vbar m12SR_bin / barwidth=0.5 group = m12SR_bin
datalabel outlineattrs=(color=cx54585A);
xaxis label="Satiety Response";
yaxis grid;
title "Distribution of Satiety Response and 12 Months";
title2 "variable: m12SR_bin";
run;

* bar plot of Weaning Method;
proc sgplot data = df noautolegend;
styleattrs datacolors = (cx154734 cx5B8C5A cxEAAA00);
vbar m9introsolid_fed3 / barwidth=0.5 datalabel group=m9introsolid_fed3
outlineattrs=(color=cx54585A);
xaxis label = 'Weaning Method' grid;
yaxis grid;
title "Distribution of Weaning Methods";
title2 "variable: m9introsolid_fed3";
run;

* histogram of Effortful Control;
proc sgplot data = df;
histogram m4effortctrl / binwidth = 1 fillattrs=(color=cx154734) datalabel;
xaxis min=1 max=7 grid;
yaxis grid;
title "Distribution of Mean Effortful Control";
title2 "variable: m4effortctrl";
run;

* plot of Weaning Method and Effortful Control;
proc sgplot data = df noautolegend;
styleattrs datacolors=(cx5B8C5A cxEAAA00 cx154734);
vbox m4effortctrl / category = m9introsolid_fed3 datalabel group = m9introsolid_fed3 
outlierattrs=(color=cx54585A symbol=circlefilled) lineattrs=(color=cx54585A)
whiskerattrs=(color=cx54585A) meanattrs=(symbol = circlefilled);
title "Distribution of Effort Control by Weaning Methods";
title2 "variables: m4effortctrl, m9introsolid_fed3";
xaxis label = "Weaning Method" grid;
yaxis label = "Effort Control" grid;
run;





* --- VISUALIZATIONS (COVARIATES) ---;

* Bar Plot and Summary of Infant Sex;

proc format;
    value sexfmt
        1 = "Female"
        2 = "male";
run;

proc sgplot data = df noautolegend;
format m1infantsex sexfmt.;
styleattrs datacolors = (cx154734 cxEAAA00);
vbar m1infantsex / barwidth = 0.5 datalabel group = m1infantsex
outlineattrs=(color=cx54585A);
title "Distribution of Infant Sex";
title2 "variable: m1infantsex";
xaxis label = "Infant Sex" grid;
yaxis grid;
run;

proc freq data = df;
tables m1infantsex;
run;

* Bar Plot and Summary of Mother's Ethnicity;
proc sgplot data = df noautolegend;
styleattrs datacolors = (cx154734 cxEAAA00);
vbar m0momethnic / barwidth = 0.5 datalabel group=m0momethnic
outlineattrs=(color=cx54585A);
title "Distribution of Mother's Ethnicity";
title2 "variable: m0momethnic";
xaxis label = "Mother's Ethnicity" grid;
yaxis grid;
run;

proc freq data = df;
tables m0momethnic;
run;

* Bar Plot and Summary of Mother's Income;
proc sgplot data = df noautolegend;
styleattrs datacolors=(cxEAAA00 cx5B8C5A cx154734);
vbar m0incomeRedCat / barwidth = 0.5 datalabel group=m0incomeRedCat
outlineattrs=(color=cx54585A);
title "Distribution of Mother's Income";
title2 "variable: m0incomeRedCat";
xaxis label = "Mother's Income Group" grid;
yaxis grid;
run;

proc freq data = df;
tables m0incomeRedCat;
run;

* Segmented Bar Plots of Mother's Income by Ethnicity;
proc sgpanel data = df noautolegend;
	styleattrs datacolors=(cxEAAA00 cx5B8C5A cx154734);
    panelby m0momethnic;
    vbar m0incomeRedCat / datalabel group=m0incomeRedCat datalabel
    outlineattrs=(color=cx54585A);
    title "Distribution of Mother's Income by Mother's Ethnicity";
    title2 "variables: m0momethnic, m0incomeRedCat";
    colaxis label="Mother's Income Group" grid;
    rowaxis grid;
run;





* --- FULL LOGISTIC REGRESSION ---;


*logistic regression model considering all variables;
*Satiety Response is Binary (low or not);
proc logistic data = df;
    class m9introsolid_fed3 m0momethnic m0incomeRedCat m1infantsex/ param=ref;
    model m12SR_bin(event="1") =
        m9introsolid_fed3
        m4effortctrl
        m9introsolid_fed3*m4effortctrl
   		m0momethnic
   		m1infantsex
   		m0incomeRedCat;
   	output out = pred_full p = pred_prob_full;
   	effectplot;
run;





* --- NON-COVARIATE + INTERACTION MODEL ---;
proc logistic data = df;
    class m9introsolid_fed3/ param=ref;
    model m12SR_bin(event="1") =
        m9introsolid_fed3
        m4effortctrl
        m9introsolid_fed3*m4effortctrl;
   	output out = pred_red p = pred_prob_red;
   	effectplot;
run;





* --- SIMPLE MODEL ---;
proc logistic data = df;
    class m9introsolid_fed3 / param=ref;
    model m12SR_bin(event="1") =
        m9introsolid_fed3;
   	output out = pred_sim p = pred_prob_sim;
run;

* --- Power Analysis ---;
proc freq data=df;
    tables m9introsolid_fed3*m12SR_bin / chisq;
run;

data powercalc;

   w = 0.3469;
   df = 2;
   alpha = 0.05;
   power = 0.80;

   /*Chi-Square critical value */
   crit_val = cinv(1 - alpha, df);

   /* non-centrality (Lambda)*/
   lambda = cnonct(crit_val, df, 1 - power);

   /*N = Lambda / w^2 */
   exact_N = lambda / (w**2);

run;













 










