/* Adapted from Final_Code_Submission.sas — SURVEY CODE section (descriptive
   stats + Mann-Kendall time trend + scatter/loess plot on Survey_3factors).
   Original reads data.Survey_3factors from an external SAS-Studio libname
   (/folders/myfolders/Active_Learning/Datasets); here it is a small inline
   DATALINES sample shaped like the real survey extract: one row per
   student response with a course "year" code (x.0 = Spring, x.5 = Fall),
   a "factor" (one of three perceived-utility survey factors), and "score".
   PROC MEANS / PROC SORT / PROC CORR KENDALL / DATA step relabeling / PROC
   SGPLOT are all unmodified from the original. */

data survey_3factors;
	length factor $ 14;
	input year score factor $;
	datalines;
2012.5 0.82 Indiv_Utility
2012.5 0.75 Theor_Utility
2012.5 0.88 Team_Situation
2013.5 0.79 Indiv_Utility
2013.5 0.71 Theor_Utility
2013.5 0.84 Team_Situation
2014.5 0.85 Indiv_Utility
2014.5 0.77 Theor_Utility
2014.5 0.90 Team_Situation
2015.5 0.81 Indiv_Utility
2015.5 0.74 Theor_Utility
2015.5 0.86 Team_Situation
2016.0 0.88 Indiv_Utility
2016.0 0.80 Theor_Utility
2016.0 0.91 Team_Situation
2017.0 0.90 Indiv_Utility
2017.0 0.82 Theor_Utility
2017.0 0.93 Team_Situation
2017.5 0.87 Indiv_Utility
2017.5 0.79 Theor_Utility
2017.5 0.89 Team_Situation
2018.0 0.92 Indiv_Utility
2018.0 0.85 Theor_Utility
2018.0 0.94 Team_Situation
;
run;

*** DESCRIPTIVE STATISTICS ON SURVEY ***;
PROC MEANS DATA=survey_3factors N MIN MEDIAN MAX MEAN STD SKEW KURT MAXDEC=3;
	VAR score year;
	class factor;
RUN;


*** MANN-KENDALL TIME TREND ANALYSIS ON THREE SURVEY FACTORS ***;
proc sort data=survey_3factors out=work.class;
   by factor;
run;
proc corr data=work.class kendall ;
   var score;
   with year;
   by factor;
   ods output Kendallcorr= newdata;
run;


*** PLOT SURVEY TIME TREND DATA AND LOESS FIT CURVE ***;
data survey_data2;
	set survey_3factors;
	length course $ 11 ;
	if year=2012.5 then course="Fall 2012";
	if year=2013.5 then course="Fall 2013";
	if year=2014.5 then course="Fall 2014";
	if year=2015.5 then course="Fall 2015";
	if year=2016.0 then course="Spring 2016";
	if year=2017.0 then course="Spring 2017";
	if year=2017.5 then course="Fall 2017";
	if year=2018.0 then course="Spring 2018";

	if factor = "Indiv_Utility" then Factor1="Perceived Individual Utility";
	if factor = "Theor_Utility" then Factor1="Perceived General Utility";
	if factor = "Team_Situation" then Factor1="Team Situation";
run;
title "Scatter Plot of Individual Utility with Time Trend line";
Proc sgplot data= survey_Data2;
	where factor="Indiv_Utility";
	scatter x=year y=score / group=factor1;
	loess x=year y=score / group=factor1 lineattrs=(color=darkblue);
	format year 4.0;
	xaxis label="Course Year" VALUES=(2012 TO 2018 BY 1);
	yaxis label="Survey Scores by Question";
run;
