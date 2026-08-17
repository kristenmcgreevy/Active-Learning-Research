/* Adapted from Final_Code_Submission.sas — INTRA-EXAM PAIRED TTEST ANALYSIS
   and INTRA-EXAM SUBTYPE ANALYSIS sections (the paper's core inferential
   tests: paired t-test of active vs. lecture-style question scores per
   honors group, and the Wilcoxon / Kruskal-Wallis rank test with Dwass-
   Steel-Critchlow-Fligner post hoc across the five active-learning
   subtypes). PROC TTEST / PROC NPAR1WAY / PROC SGPLOT calls are
   unmodified from the original; only the two feeder datasets
   (Fin.All_Years_Active_DEIDENT, Fin.All_Years_Subtype_DEIDENT) are
   replaced with small inline samples shaped like the originals' output
   (one row per student/exam with Active_Score vs NotActive_Score paired
   by honors; one row per student/exam/subtype with subtype_percent). */

data All_Years_Active_DEIDENT;
	length honors 8;
	input honors Active_Score NotActive_Score;
	datalines;
0 0.91 0.85
0 0.88 0.80
0 0.93 0.86
0 0.79 0.74
0 0.95 0.88
0 0.84 0.79
0 0.90 0.83
0 0.87 0.81
1 0.97 0.92
1 0.95 0.90
1 0.98 0.94
1 0.93 0.89
1 0.96 0.91
1 0.94 0.90
;
run;

data All_Years_Subtype_DEIDENT;
	length subtype $1;
	input subtype $ subtype_percent;
	datalines;
C 0.92
C 0.88
C 0.95
C 0.90
C 0.93
O 0.85
O 0.80
O 0.83
O 0.78
O 0.86
A 0.75
A 0.70
A 0.72
A 0.68
A 0.77
R 0.65
R 0.60
R 0.63
R 0.58
R 0.67
E 0.55
E 0.50
E 0.53
E 0.48
E 0.57
;
run;

**************************************************************;
************* INTRA-EXAM PAIRED TTEST ANALYSIS ***************;
**************************************************************;

proc ttest data=All_Years_Active_DEIDENT;
	by honors;
	paired Active_Score*NotActive_Score;
run;

**************************************************************;
*************** INTRA-EXAM SUBTYPE ANALYSIS ******************;
**************************************************************;
*** ANOVA And GLM assume normal distribution. Since our data cluster around 90% and are not normal,
I perform a nonparametric rank test instead, which is wilcoxon/ kruskal wallis ***;

*** DESCRIPTIVE STATISTICS ***;
proc means data= All_Years_Subtype_DEIDENT n min median mean max;
	var subtype_percent;
	class subtype;
run;
proc sort data=All_Years_Subtype_DEIDENT;
	by subtype;
run;

*** INTRA-EXAM SUBTYPE WILCOXON RANK SUM TEST ***;
proc npar1way data=All_Years_Subtype_DEIDENT wilcoxon;
	class subtype;
	var subtype_percent;
run;

*** Overall Wilcoxon is significant, so proceed with pairwise tests.
Bonferroni is too conservative but the Dwass Steel Crichtlow Flinger has
family wise error rate protection built into it. ***;

*** POST-HOC INTRA-EXAM SUBTYPE WILCOXON RANK SUM TEST WITH DSCF CORRECTION ***;
proc npar1way data=All_Years_Subtype_DEIDENT wilcoxon DSCF;
	class subtype;
	var subtype_percent;
run;

*** BOXPLOT OF SUBTYPE SCORES ***;
proc sgplot data=All_Years_Subtype_DEIDENT;
	vbox subtype_percent /category=subtype ;
	yaxis label="Percent Correct" ;
	xaxis label="Active Learning Subtype";
run;
