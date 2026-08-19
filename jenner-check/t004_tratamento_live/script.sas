/* Adapted from 1_01_Tratamento_Input_AUX.sas (Bpalhinhas/BAIE_IRRB_CSRBB_2911)
   Macro: TratamentoLive
   Original macro takes the bank's core-banking "LIVE" extract, keeps only the
   baseline economic scenario (ID_EconScenario=1), and parses the composite
   dot-separated ID_Account key (client.natureza.sequencia) into its parts
   with SCAN, rebuilds a zero-padded operation id with CATS/PUT(...,Z3./Z15.),
   and special-cases account-type 90 and the 22300 product family. Definition
   kept verbatim; only the output libname (AUX - a network drive in the
   original) changed to WORK, and the input is a mock LIVE-shaped extract
   built from the exact fields the macro itself reads. */

%MACRO TratamentoLive(LIVE);

DATA WORK.T_LIVE(DROP= ID_CLIENTE SEQUENCIA SEQ ID_OPERACAO_A ID_OPERACAO_I);
	SET &LIVE.;
	WHERE ID_EconScenario=1;
	ID_CLIENTE = scan(ID_Account, 1, '.');
    NATUREZA = scan(ID_Account, 2, '.');
    SEQUENCIA = scan(ID_Account, 3, '.');
	SEQ = INPUT(SEQUENCIA,3.);
	ID_OPERACAO_A = CATS(ID_CLIENTE, NATUREZA, PUT(SEQ,Z3.));
	ID_OPERACAO_I = INPUT(scan(ID_OPERACAO_A, 1, '.'),15.);
	IF INDEX(ID_Account, '.') = 0 THEN ID_OPERACAO=ID_Account;
		ELSE ID_OPERACAO=PUT(ID_OPERACAO_I,Z15.);
	IF INDEX(ID_Account,'22300') THEN ID_OPERACAO=PUT(ID_OPERACAO_I,Z15.);
	IF NATUREZA='90' THEN CONTA_BAL='9000';

	RUN;


%MEND;

/* Mock LIVE extract - composite ID_Account keys (client.natureza.sequencia),
   a mix of scenario 1 (kept) and scenario 2 (dropped by the WHERE clause),
   one row with NATUREZA='90' to exercise the CONTA_BAL special case, one
   row with no dot in ID_Account to exercise the INDEX()=0 branch */
data work.live_in;
	length ID_Account $20 CONTA_BAL $4;
	input ID_EconScenario ID_Account $;
	datalines;
1 1234567890.10.001
1 1234567891.90.002
2 1234567892.10.003
1 22300556677
;
run;

%TratamentoLive(work.live_in);

proc print data=work.t_live;
	title "T_LIVE after TratamentoLive";
run;
