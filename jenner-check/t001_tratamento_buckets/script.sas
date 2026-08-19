/* Adapted from 1_01_Tratamento_Input_AUX.sas (Bpalhinhas/BAIE_IRRB_CSRBB_2911)
   Macro: Tratamento_Buckets
   Original macro keeps four columns from an input BUCKETS table (the maturity
   bucket definitions used later to project cashflow ladders). Definition kept
   verbatim; only the output libname changed from AUX (network drive in the
   original) to WORK, and the call below feeds it mock bucket data instead of
   the bank's real BUCKETS table. */

%MACRO Tratamento_Buckets(BUCKETS);

DATA WORK.T_BUCKETS(KEEP=Inicio Fim Categoria Midpoint);
	SET &BUCKETS.;
	RUN;

%MEND;

/* Mock maturity-bucket table shaped like the BUCKETS input the macro expects */
data work.buckets_in;
	length Categoria $12;
	input Inicio Fim Categoria $ Midpoint Extra;
	datalines;
0 30 Overnight 15 1
31 90 1to3M 60 2
91 180 3to6M 135 3
181 365 6to12M 270 4
366 1095 1to3Y 730 5
;
run;

%Tratamento_Buckets(work.buckets_in);

proc print data=work.t_buckets;
	title "T_BUCKETS after Tratamento_Buckets";
run;

proc contents data=work.t_buckets varnum;
run;
