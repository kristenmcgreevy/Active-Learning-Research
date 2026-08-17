/* Caller for the %Active_Count macro defined in Final_Code_Submission.sas
   (INTRA-EXAM ACTIVE AND LECTURE SCORE section). The macro is unmodified
   from the original — same body, same array/retain/DIVIDE logic. The
   original calls it against data2.&label1._merged, an external per-year
   roster libname'd from /folders/myfolders/Active_Learning/Data_ActiveLabel
   that isn't in the repo; here we build a small mock roster with the same
   shape (idnumber, unit, act_Q-series and sub_Q-series tags, A_#_0##  per-question scores)
   and call the macro once with a small question count (qnum=3 per exam)
   instead of the real per-year counts (e.g. 56/60/52), so the run stays
   small while exercising the exact macro logic. Output libname "fin" is
   redirected to a local WORK-relative path instead of the original
   /folders/myfolders/Active_Learning/Final_Comparison_Data. */

libname fin "%sysfunc(pathname(work))";
libname data2 "%sysfunc(pathname(work))";

data data2.mock_merged;
	length idnumber $6;
	array act{64} act_Q001-act_Q064 (3*"Active" "NotActive" 60*"NotActive");
	array sub{64} sub_Q001-sub_Q064 (3*"C" "O" 60*"C");
	array a1{3} A_1_001-A_1_003;
	array a2{3} A_2_001-A_2_003;
	array a3{3} A_3_001-A_3_003;
	do rownum = 1 to 6;
		idnumber = cats("S", put(rownum, z3.));
		do unit = 1 to 3;
			do i = 1 to 3;
				if unit=1 then a1{i} = mod(rownum+i, 2);
				if unit=2 then a2{i} = mod(rownum+i+1, 2);
				if unit=3 then a3{i} = mod(rownum+i+2, 2);
			end;
			output;
		end;
	end;
	drop rownum i;
run;

%MACRO Active_Count(label1, qnum1, qnum2, qnum3);
data &label1._active_count;
	set data2.&label1._merged;
	retain  Exam1_active_score Exam2_active_score Exam3_active_score
			Exam1_NOTact_score Exam2_NOTact_score Exam3_NOTact_score 0;

	array act{*} act_Q001-act_Q064;
	array sub{*} sub_Q001-sub_Q064;

	array ex1{*} A_1_001-A_1_0&qnum1.;
	array ex2{*} A_2_001-A_2_0&qnum2.;
	array ex3{*} A_3_001-A_3_0&qnum3.;

	Exam1_active_score=0; Exam1_NOTact_score=0;
	if unit=1 then
		do i=1 to &qnum1.;
		if act{i}="Active" then Exam1_active_score= Exam1_active_score + SUM(of ex1{i});
		else Exam1_NOTact_score= Exam1_NOTact_score + SUM(of ex1{i});
		end;

	Exam2_active_score=0; Exam2_NOTact_score=0;
	if unit=2 then
		do i=1 to &qnum2.;
		if act{i}="Active" then Exam2_active_score= Exam2_active_score + SUM(of ex2{i});
		else Exam2_NOTact_score= Exam2_NOTact_score + SUM(of ex2{i});
		end;

	Exam3_active_score=0; Exam3_NOTact_score=0;
	if unit=3 then
		do i=1 to &qnum3.;
		if act{i}="Active" then Exam3_active_score= Exam3_active_score + SUM(of ex3{i});
		else Exam3_NOTact_score= Exam3_NOTact_score + SUM(of ex3{i});
		end;
run;
proc print data= &label1._active_count (obs=15);
	var idnumber act_Q010 Exam1_active_score Exam1_NOTact_score Exam2_active_score Exam2_NOTact_score Exam3_active_score;
run;
proc print data=&label1._active_count (obs=10);
	var A_3_001-A_3_0&qnum3.;
run;
data &label1._active_count_2;
	set &label1._active_count;
	retain  Exam1_active_count Exam2_active_count Exam3_active_count
			Exam1_NOT_count Exam2_NOT_count Exam3_NOT_count 0;
	array act{*} act_Q001-act_Q064;
	array ex1{*} A_1_001-A_1_0&qnum1.;
	array ex2{*} A_2_001-A_2_0&qnum2.;
	array ex3{*} A_3_001-A_3_0&qnum3.;

	Exam1_active_count=0; Exam1_NOT_count=0; exam1_missing_active=0; exam1_missing_NOT=0;
	if unit=1 then
	do i=1 to &qnum1.;
		if act{i}="Active" and ex1{i}^=. then Exam1_active_count = Exam1_active_count + 1;
		else if act{i}^="Active" and ex1{i}^=. then Exam1_NOT_count = Exam1_NOT_count +1;
		else if act{i}="Active" then Exam1_missing_active= exam1_missing_active +1;
		else if act{i}^="Active" then Exam1_missing_NOT = exam1_missing_NOT + 1;
	end;
	Exam1_active_count=Exam1_active_count-exam1_missing_active;
	Exam1_NOT_count=Exam1_NOT_count-exam1_missing_NOT;

	Exam2_active_count=0; Exam2_NOT_count=0; exam2_missing_active=0; exam2_missing_NOT=0;
	if unit=2 then
	do i=1 to &qnum2.;
		if act{i}="Active" and ex2{i}^=. then Exam2_active_count = Exam2_active_count + 1;
		else if act{i}^="Active" and ex2{i}^=. then Exam2_NOT_count = Exam2_NOT_count +1;
		else if act{i}="Active" then Exam2_missing_active= exam2_missing_active +1;
		else if act{i}^="Active" then Exam2_missing_NOT = exam2_missing_NOT + 1;
	end;
	Exam2_active_count=Exam2_active_count-exam2_missing_active;
	Exam2_NOT_count=Exam2_NOT_count-exam2_missing_NOT;

	Exam3_active_count=0; Exam3_NOT_count=0; exam3_missing_active=0; exam3_missing_NOT=0;
	if unit=3 then
	do i=1 to &qnum3.;
		if act{i}="Active" and ex3{i}^=. then Exam3_active_count = Exam3_active_count + 1;
		else if act{i}^="Active" and ex3{i}^=. then Exam3_NOT_count = Exam3_NOT_count +1;
		else if act{i}="Active" then Exam3_missing_active= exam3_missing_active +1;
		else if act{i}^="Active" then Exam3_missing_NOT = exam3_missing_NOT + 1;
	end;
	Exam3_active_count=Exam3_active_count-exam3_missing_active;
	Exam3_NOT_count=Exam3_NOT_count-exam3_missing_NOT;

	 exam1tot= &qnum1.; exam2tot= &qnum2.; exam3tot= &qnum3.;
run;
proc print data=&label1._active_count_2 (obs=10);
	var Exam1_active_score Exam1_NOTact_score Exam1_active_count Exam1_NOT_count exam1tot;
run;

*** Proportion of each type of question (ACTIVE OR NOT) correct ***;
*** This is already corrected for missing responses in the count of active learning ***;

data fin.&label1._active;
	set &label1._active_count_2;

	Exam1_Active_Final = DIVIDE(Exam1_active_score, Exam1_active_count);
	Exam2_Active_Final = DIVIDE(Exam2_active_score, Exam2_active_count);
	Exam3_Active_Final = DIVIDE(Exam3_active_score, Exam3_active_count);

	Exam1_NOT_Final = DIVIDE(Exam1_NOTact_score, Exam1_NOT_count);
	Exam2_NOT_Final = DIVIDE(Exam2_NOTact_score, Exam2_NOT_count);
	Exam3_NOT_Final = DIVIDE(Exam3_NOTact_score, Exam3_NOT_count);

run;
proc print data=fin.&label1._active (obs=30);
	var Exam1_active_Final Exam1_NOT_Final Exam1_Active_score Exam1_active_count
		Exam2_active_Final Exam2_NOT_Final Exam2_Active_score Exam2_active_count
		Exam3_active_Final Exam3_NOT_Final Exam3_Active_score Exam3_active_count;
run;
%MEND;

*** CALLING THE MACRO FOR THE MOCK DATASET ***;
%Active_Count(mock, 3, 3, 3);
