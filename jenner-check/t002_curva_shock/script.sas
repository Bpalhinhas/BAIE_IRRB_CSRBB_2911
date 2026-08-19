/* Adapted from 3_01_SOTs.sas (Bpalhinhas/BAIE_IRRB_CSRBB_2911)
   Macro: AuxCalculoCurvaShock
   Original macro builds a full daily calendar (DIAS 0..10958, ~30 years -
   kept verbatim) then LEFT JOINs the EUR and USD interest-rate shock curves
   onto it by day offset, producing the combined EVE shock-curve table used
   downstream. Definition kept verbatim; only the output libname changed from
   AUX (network drive in the original) to WORK, and the two SHOCK inputs are
   mock curves shaped like the bank's real EUR/USD shock tables. */

%MACRO AuxCalculoCurvaShock(SHOCK_EUR, SHOCK_USD, AUX_SHOCKS);

DATA WORK.DIAS;
	DO DIAS=0 TO 10958
;
	OUTPUT;
	END;
RUN;


PROC SQL;
	CREATE TABLE WORK.PROJECAO_SHOCKS AS
		SELECT D.*
		,S.DATAS
		,S.BASELINE AS BASELINE_EUR
		,S.PARALLEL_UP AS PARALLEL_UP_EUR
		,S.PARALLEL_DOWN AS PARALLEL_DOWN_EUR
		,S.RATE_UP AS RATE_UP_EUR
		,S.RATE_DOWN AS RATE_DOWN_EUR
		,S.STEEPENER AS STEEPENER_EUR
		,S.FLATTENER AS FLATTENER_EUR

	FROM WORK.DIAS D
	LEFT JOIN &SHOCK_EUR. S
	ON D.DIAS=S.DIAS;
	QUIT;

PROC SQL;
	CREATE TABLE WORK.PROJECAO_SHOCKS AS
		SELECT D.*
		,S.BASELINE AS BASELINE_USD
		,S.PARALLEL_UP AS PARALLEL_UP_USD
		,S.PARALLEL_DOWN AS PARALLEL_DOWN_USD
		,S.RATE_UP AS RATE_UP_USD
		,S.RATE_DOWN AS RATE_DOWN_USD
		,S.STEEPENER AS STEEPENER_USD
		,S.FLATTENER AS FLATTENER_USD

	FROM WORK.PROJECAO_SHOCKS D
	LEFT JOIN &SHOCK_USD. S
	ON D.DIAS=S.DIAS;
	QUIT;

%MEND;

/* Mock EUR/USD shock curves - a handful of day offsets, shaped like the
   bank's real curve tables (baseline + parallel/rate/steepener/flattener
   shock scenarios), values fabricated */
data work.shock_eur;
	length DATAS 8;
	input DIAS DATAS date9. BASELINE PARALLEL_UP PARALLEL_DOWN RATE_UP RATE_DOWN STEEPENER FLATTENER;
	format DATAS date9.;
	datalines;
0 17SEP2024 2.50 3.50 1.50 3.00 2.00 2.80 2.20
30 17OCT2024 2.55 3.55 1.55 3.05 2.05 2.85 2.25
90 16DEC2024 2.60 3.60 1.60 3.10 2.10 2.90 2.30
;
run;

data work.shock_usd;
	length DATAS 8;
	input DIAS DATAS date9. BASELINE PARALLEL_UP PARALLEL_DOWN RATE_UP RATE_DOWN STEEPENER FLATTENER;
	format DATAS date9.;
	datalines;
0 17SEP2024 4.75 5.75 3.75 5.25 4.25 5.05 4.45
30 17OCT2024 4.80 5.80 3.80 5.30 4.30 5.10 4.50
90 16DEC2024 4.85 5.85 3.85 5.35 4.35 5.15 4.55
;
run;

%AuxCalculoCurvaShock(work.shock_eur, work.shock_usd, work.projecao_shocks);

proc print data=work.projecao_shocks(obs=5);
	where dias in (0, 30, 90);
	title "PROJECAO_SHOCKS after AuxCalculoCurvaShock";
run;
