/* Caller for the %Active_Subtype macro defined in Final_Code_Submission.sas
   (INTRA-EXAM SUBTYPE SCORE section). Macro body is unmodified from the
   original — same retain/array/DIVIDE logic across the five subtype codes
   (C/O/A/R/E). The original calls it against data2.&label1._merged, an
   external roster libname'd from
   /folders/myfolders/Active_Learning/Data_ActiveLabel that isn't in the
   repo; here a small mock roster with the same shape (idnumber, unit,
   sub_Q* subtype tags, A_#_0## per-question scores) stands in, and the
   macro is called once with a small question count (qnum=5 per exam,
   covering all five subtypes) instead of the real per-year counts (e.g.
   56/60/52). Output libname "fin" is redirected to a local WORK-relative
   path instead of the original
   /folders/myfolders/Active_Learning/Final_Comparison_Data. */

libname fin "%sysfunc(pathname(work))";
libname data2 "%sysfunc(pathname(work))";

data data2.mock_merged;
	length idnumber $6;
	array sub{64} sub_Q001-sub_Q064 ("C" "O" "A" "R" "E" 59*"C");
	array a1{5} A_1_001-A_1_005;
	array a2{5} A_2_001-A_2_005;
	array a3{5} A_3_001-A_3_005;
	do rownum = 1 to 6;
		idnumber = cats("S", put(rownum, z3.));
		do unit = 1 to 3;
			do i = 1 to 5;
				if unit=1 then a1{i} = mod(rownum+i, 2);
				if unit=2 then a2{i} = mod(rownum+i+1, 2);
				if unit=3 then a3{i} = mod(rownum+i+2, 2);
			end;
			output;
		end;
	end;
	drop rownum i;
run;

%MACRO Active_Subtype(label1, qnum1, qnum2, qnum3);
data &label1._subtype_count;
	set data2.&label1._merged;
	retain  Exam1_sub_C_score Exam1_sub_O_score Exam1_sub_A_score Exam1_sub_R_score Exam1_sub_E_score
			Exam2_sub_C_score Exam2_sub_O_score Exam2_sub_A_score Exam2_sub_R_score Exam2_sub_E_score
			Exam3_sub_C_score Exam3_sub_O_score Exam3_sub_A_score Exam3_sub_R_score Exam3_sub_E_score

			Exam1_sub_C_count Exam1_sub_O_count Exam1_sub_A_count Exam1_sub_R_count Exam1_sub_E_count
			Exam2_sub_C_count Exam2_sub_O_count Exam2_sub_A_count Exam2_sub_R_count Exam2_sub_E_count
			Exam3_sub_C_count Exam3_sub_O_count Exam3_sub_A_count Exam3_sub_R_count Exam3_sub_E_count 0;

	array sub{*} sub_Q001-sub_Q064;

	array ex1{*} A_1_001-A_1_0&qnum1.;
	array ex2{*} A_2_001-A_2_0&qnum2.;
	array ex3{*} A_3_001-A_3_0&qnum3.;

	Exam1_sub_C_score=0; Exam1_sub_O_score=0; Exam1_sub_A_score=0; Exam1_sub_R_score=0; Exam1_sub_E_score=0;
 	Exam1_sub_C_count=0; Exam1_sub_O_count=0; Exam1_sub_A_count=0; Exam1_sub_R_count=0; Exam1_sub_E_count=0;
	if unit=1 then
		do i=1 to &qnum1.;
		if sub{i} = "C" then Exam1_sub_C_score= Exam1_sub_C_score + SUM(of ex1{i});
		else if sub{i} = "O" then Exam1_sub_O_score= Exam1_sub_O_score + SUM(of ex1{i});
		else if sub{i} = "A" then Exam1_sub_A_score= Exam1_sub_A_score + SUM(of ex1{i});
		else if sub{i} = "R" then Exam1_sub_R_score= Exam1_sub_R_score + SUM(of ex1{i});
		else if sub{i} = "E" then Exam1_sub_E_score= Exam1_sub_E_score + SUM(of ex1{i});

		if sub{i}="C" and ex1{i}^=. then Exam1_sub_C_count = Exam1_sub_C_count + 1;
		else if sub{i}="O" and ex1{i}^=. then Exam1_sub_O_count = Exam1_sub_O_count + 1;
		else if sub{i}="A" and ex1{i}^=. then Exam1_sub_A_count = Exam1_sub_A_count + 1;
		else if sub{i}="R" and ex1{i}^=. then Exam1_sub_R_count = Exam1_sub_R_count + 1;
		else if sub{i}="E" and ex1{i}^=. then Exam1_sub_E_count = Exam1_sub_E_count + 1;
		end;

	Exam2_sub_C_score=0; Exam2_sub_O_score=0; Exam2_sub_A_score=0; Exam2_sub_R_score=0; Exam2_sub_E_score=0;
	Exam2_sub_C_count=0; Exam2_sub_O_count=0; Exam2_sub_A_count=0; Exam2_sub_R_count=0; Exam2_sub_E_count=0;
	if unit=2 then
		do i=1 to &qnum2.;
		if sub{i} = "C" then Exam2_sub_C_score= Exam2_sub_C_score + SUM(of ex2{i});
		else if sub{i} = "O" then Exam2_sub_O_score= Exam2_sub_O_score + SUM(of ex2{i});
		else if sub{i} = "A" then Exam2_sub_A_score= Exam2_sub_A_score + SUM(of ex2{i});
		else if sub{i} = "R" then Exam2_sub_R_score= Exam2_sub_R_score + SUM(of ex2{i});
		else if sub{i} = "E" then Exam2_sub_E_score= Exam2_sub_E_score + SUM(of ex2{i});

		if sub{i}="C" and ex2{i}^=. then Exam2_sub_C_count = Exam2_sub_C_count + 1;
		else if sub{i}="O" and ex2{i}^=. then Exam2_sub_O_count = Exam2_sub_O_count + 1;
		else if sub{i}="A" and ex2{i}^=. then Exam2_sub_A_count = Exam2_sub_A_count + 1;
		else if sub{i}="R" and ex2{i}^=. then Exam2_sub_R_count = Exam2_sub_R_count + 1;
		else if sub{i}="E" and ex2{i}^=. then Exam2_sub_E_count = Exam2_sub_E_count + 1;

		end;

	Exam3_sub_C_score=0; Exam3_sub_O_score=0; Exam3_sub_A_score=0; Exam3_sub_R_score=0; Exam3_sub_E_score=0;
	Exam3_sub_C_count=0; Exam3_sub_O_count=0; Exam3_sub_A_count=0; Exam3_sub_R_count=0; Exam3_sub_E_count=0;
	if unit=3 then
		do i=1 to &qnum3.;
		if sub{i} = "C" then Exam3_sub_C_score= Exam3_sub_C_score + SUM(of ex3{i});
		else if sub{i} = "O" then Exam3_sub_O_score= Exam3_sub_O_score + SUM(of ex3{i});
		else if sub{i} = "A" then Exam3_sub_A_score= Exam3_sub_A_score + SUM(of ex3{i});
		else if sub{i} = "R" then Exam3_sub_R_score= Exam3_sub_R_score + SUM(of ex3{i});
		else if sub{i} = "E" then Exam3_sub_E_score= Exam3_sub_E_score + SUM(of ex3{i});

		if sub{i}="C" and ex3{i}^=. then Exam3_sub_C_count = Exam3_sub_C_count + 1;
		else if sub{i}="O" and ex3{i}^=. then Exam3_sub_O_count = Exam3_sub_O_count + 1;
		else if sub{i}="A" and ex3{i}^=. then Exam3_sub_A_count = Exam3_sub_A_count + 1;
		else if sub{i}="R" and ex3{i}^=. then Exam3_sub_R_count = Exam3_sub_R_count + 1;
		else if sub{i}="E" and ex3{i}^=. then Exam3_sub_E_count = Exam3_sub_E_count + 1;
		end;
run;
proc print data=&label1._subtype_count (obs=10);
	var Exam1_sub_C_score Exam1_sub_C_count Exam2_sub_C_score
		Exam2_sub_C_count Exam3_sub_C_score Exam3_sub_C_count;
run;
*** calculating percentage for each subtype ***;

data fin.&label1._subtype_count_2;
	set &label1._subtype_count;

	Exam1_Sub_Final_C = DIVIDE(Exam1_sub_C_score, Exam1_sub_C_count);
	Exam2_Sub_Final_C = DIVIDE(Exam2_sub_C_score, Exam2_sub_C_count);
	Exam3_Sub_Final_C = DIVIDE(Exam3_sub_C_score, Exam3_sub_C_count);

	Exam1_Sub_Final_O = DIVIDE(Exam1_sub_O_score, Exam1_sub_O_count);
	Exam2_Sub_Final_O = DIVIDE(Exam2_sub_O_score, Exam2_sub_O_count);
	Exam3_Sub_Final_O = DIVIDE(Exam3_sub_O_score, Exam3_sub_O_count);

	Exam1_Sub_Final_A = DIVIDE(Exam1_sub_A_score, Exam1_sub_A_count);
	Exam2_Sub_Final_A = DIVIDE(Exam2_sub_A_score, Exam2_sub_A_count);
	Exam3_Sub_Final_A = DIVIDE(Exam3_sub_A_score, Exam3_sub_A_count);

	Exam1_Sub_Final_R = DIVIDE(Exam1_sub_R_score, Exam1_sub_R_count);
	Exam2_Sub_Final_R = DIVIDE(Exam2_sub_R_score, Exam2_sub_R_count);
	Exam3_Sub_Final_R = DIVIDE(Exam3_sub_R_score, Exam3_sub_R_count);

	Exam1_Sub_Final_E = DIVIDE(Exam1_sub_E_score, Exam1_sub_E_count);
	Exam2_Sub_Final_E = DIVIDE(Exam2_sub_E_score, Exam2_sub_E_count);
	Exam3_Sub_Final_E = DIVIDE(Exam3_sub_E_score, Exam3_sub_E_count);

run;
proc print data= fin.&label1._subtype_count_2 (obs=10);
	var Exam1_Sub_Final_C Exam2_Sub_Final_C Exam3_Sub_Final_C Exam1_Sub_Final_R Exam2_Sub_Final_R Exam3_Sub_Final_R ;
run;
%MEND;

*** CALLING THE MACRO FOR THE MOCK DATASET ***;
%Active_Subtype(mock, 5, 5, 5);
