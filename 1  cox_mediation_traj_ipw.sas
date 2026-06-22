/*1. The impact of birth weight, body size at age 10, and baseline BMI on CD and UC*/
	proc phreg data=CKB4;
	  class BW_group(ref="2") Body_size(ref="2") BMI_Group(ref="2") PRS_R_CD_Group Smoke_maternal Breastfed Sex Ethnic_group 
			Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group /param=ref ref=first ;
	  model CD_time_all*CD_occ(0)=BW_group Body_size BMI_Group PRS_R_CD_Group age Smoke_maternal Breastfed Sex Ethnic_group 
			Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group eGFR/ rl;
	run;

	proc phreg data=CKB4;
	  class BW_group(ref="2") Body_size(ref="2") BMI_Group(ref="2")  PRS_R_UC_Group Smoke_maternal Breastfed Sex Ethnic_group 
			Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group /param=ref ref=first ;
	  model UC_time_all*UC_occ(0)=BW_group Body_size BMI_Group PRS_R_UC_Group age Smoke_maternal Breastfed Sex Ethnic_group 
			Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group eGFR/ rl;
	run;


/*2. Mediation Analysis*/
/*	CD */
	/*BW¡úBody_size_10¡úOutcome*/
		proc causalmed data=med poutcomemod pmedmod ;
			class bw_group2 Body_size2 BMI_Group PRS_R_CD_Group Smoke_maternal Breastfed Sex Ethnic_group 
				Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group /ref=first;
			mediator Body_size2(event='1') = bw_group2(treat='1');
			model CD_time_all*CD_occ(0) = bw_group2 | Body_size2 / coxph;
			covar BMI_Group PRS_R_CD_Group Smoke_maternal Breastfed Sex Ethnic_group 
				Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group age eGFR ;
		run;

	/*BW¡úBMI¡úOutcome*/
		proc causalmed data=med poutcomemod pmedmod ;
			class bw_group2 Body_size BMI_Group2 PRS_R_CD_Group Smoke_maternal Breastfed Sex Ethnic_group 
				Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group /ref=first;
			mediator BMI_Group2(event='1') = bw_group2(treat='1');
			model CD_time_all*CD_occ(0) = bw_group2 | BMI_Group2 / coxph;
			covar Body_size PRS_R_CD_Group Smoke_maternal Breastfed Sex Ethnic_group 
				Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group age eGFR ;
		run;

	/*Body_size_10¡úBMI¡úOutcome*/
		proc causalmed data=med poutcomemod pmedmod ;
			class bw_group Body_size2 BMI_Group2 PRS_R_CD_Group Smoke_maternal Breastfed Sex Ethnic_group 
				Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group /ref=first;
			mediator BMI_Group2(event='1') = Body_size2(treat='1');
			model CD_time_all*CD_occ(0) = Body_size2 | Body_size2 / coxph;
			covar bw_group PRS_R_CD_Group Smoke_maternal Breastfed Sex Ethnic_group 
				Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group age eGFR ;
		run;

/*	UC */
	/*BW¡úBody_size_10¡úOutcome*/
		proc causalmed data=med poutcomemod pmedmod ;
			class bw_group2 Body_size2 BMI_Group PRS_R_UC_Group Smoke_maternal Breastfed Sex Ethnic_group 
				Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group /ref=first;
			mediator Body_size2(event='1') = bw_group2(treat='1');
			model UC_time_all*UC_occ(0) = bw_group2 | Body_size2 / coxph;
			covar BMI_Group PRS_R_UC_Group Smoke_maternal Breastfed Sex Ethnic_group 
				Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group age eGFR ;
		run;

	/*	BW¡úBMI¡úOutcome*/
		proc causalmed data=med poutcomemod pmedmod ;
			class bw_group2 Body_size BMI_Group2 PRS_R_UC_Group Smoke_maternal Breastfed Sex Ethnic_group 
				Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group /ref=first;
			mediator BMI_Group2(event='1') = bw_group2(treat='1');
			model UC_time_all*UC_occ(0) = bw_group2 | BMI_Group2 / coxph;
			covar Body_size PRS_R_UC_Group Smoke_maternal Breastfed Sex Ethnic_group 
				Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group age eGFR ;
		run;

	/*	Body_size_10¡úBMI¡úOutcome*/
		proc causalmed data=med poutcomemod pmedmod ;
			class bw_group Body_size2 BMI_Group2 PRS_R_UC_Group Smoke_maternal Breastfed Sex Ethnic_group 
				Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group /ref=first;
			mediator BMI_Group2(event='1') = Body_size2(treat='1');
			model UC_time_all*UC_occ(0) = Body_size2 | Body_size2 / coxph;
			covar bw_group PRS_R_UC_Group Smoke_maternal Breastfed Sex Ethnic_group 
				Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group age eGFR ;
		run;


/*3. Trajectory Analysis*/
	%macro traj3;
		 %do i=1 %to 10;
			PROC TRAJ DATA=traj OUTPLOT=x.OP_3m_&i. OUTSTAT=x.OS_3m_&i. OUT=x.OF_3m_&i. OUTEST=x.OE_3m_&i. ITDETAIL;
				ID Participant_ID; VAR BW_group Body_size BMI_Group; INDEP age0 age10 age;
				MODEL CNORM; MIN 0;MAX 70; NGROUPS &i.; 
				%if &i.=1 %then ORDER 3;; 
				%if &i.=2 %then ORDER 3 3;; 
				%if &i.=3 %then ORDER 3 3 3;; 
				%if &i.=4 %then ORDER 3 3 3 3;; 
				%if &i.=5 %then ORDER 3 3 3 3 3;; 
				%if &i.=6 %then ORDER 3 3 3 3 3 3;; 
				%if &i.=7 %then ORDER 3 3 3 3 3 3 3;; 			
				%if &i.=8 %then ORDER 3 3 3 3 3 3 3 3;; 			
				%if &i.=9 %then ORDER 3 3 3 3 3 3 3 3 3;; 
				%if &i.=10 %then ORDER 3 3 3 3 3 3 3 3 3 3;; 		
			RUN;
			%trajplotnew(x.OP_3m_&i.,x.OS_3m_&i.,'BMI',"&i. groups",'Body Size','Age')
		%end;
	%mend;
	%traj3;

	%trajplotnew(x.OP_3m_5,x.OS_3m_5,'BMI',"&i. groups",'Body Size','Age')


/*4. Risk of CD and UC associated with each trajectory group and PRS*/
	/*model 1*/
	proc phreg data=traj;
	  class group(ref="3") PRS_R_CD_Group sex/param=ref ref=first;
	  model CD_time_all*CD_occ(0)=group PRS_R_CD_Group Age Sex/ rl;
	run;

	proc phreg data=traj;
	  class group(ref="3") PRS_R_UC_Group sex/param=ref ref=first;
	  model UC_time_all*UC_occ(0)=group PRS_R_UC_Group Age Sex/ rl;
	run;

	/*model 2*/
	proc phreg data=traj;
	  class group(ref="3") PRS_R_CD_Group Smoke_maternal Breastfed Sex Ethnic_group Education 
			Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group/param=ref ref=first;
	  model CD_time_all*CD_occ(0)=group PRS_R_CD_Group Age Smoke_maternal Breastfed Sex Ethnic_group 
			Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group eGFR/rl;
	run;

	proc phreg data=traj;
	  class group(ref="3") PRS_R_UC_Group Smoke_maternal Breastfed Sex Ethnic_group Education 
			Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group/param=ref ref=first;
	  model UC_time_all*UC_occ(0)=group PRS_R_UC_Group Age Smoke_maternal Breastfed Sex Ethnic_group 
			Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group eGFR/rl;
	run;


/*5. Trajectory Grouping and Risk Stratification Analysis of PRS vs. CD and UC */
	/*by PRS*/
	proc sort data=traj;by PRS_R_CD_Group;run;
	proc phreg data=traj;
	  by PRS_R_CD_Group;
	  class group(ref="3") Smoke_maternal Breastfed Sex Ethnic_group Education 
			Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group/param=ref ref=first;
	  model CD_time_all*CD_occ(0)=group Age Smoke_maternal Breastfed Sex Ethnic_group 
			Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group eGFR/rl;
	run;

	proc sort data=traj;by PRS_R_UC_Group;run;
	proc phreg data=traj;
	  by PRS_R_UC_Group;
	  class group(ref="3") Smoke_maternal Breastfed Sex Ethnic_group Education 
			Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group/param=ref ref=first;
	  model UC_time_all*UC_occ(0)=group Age Smoke_maternal Breastfed Sex Ethnic_group 
			Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group eGFR/rl;
	run;

	/*by trajectory*/
	proc sort data=traj;by group;run;
	proc phreg data=traj;
	  by group;
	  class PRS_R_CD_Group Smoke_maternal Breastfed Sex Ethnic_group Education 
			Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group/param=ref ref=first;
	  model CD_time_all*CD_occ(0)=Age PRS_R_CD_Group Smoke_maternal Breastfed Sex Ethnic_group 
			Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group eGFR/rl;
	run;

	proc sort data=traj;by group;run;
	proc phreg data=traj;
	  by group;
	  class PRS_R_UC_Group Smoke_maternal Breastfed Sex Ethnic_group Education 
			Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group/param=ref ref=first;
	  model UC_time_all*UC_occ(0)=Age PRS_R_UC_Group Smoke_maternal Breastfed Sex Ethnic_group 
			Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group eGFR/rl;
	run;


/*6. Additive and Multiplicative Interactions Between Trajectory and PRS on the Risks of CD and UC */
	data traj1;set traj;

	if group=3     then group_1=0;  if group =1      then group_1=1;
	if group=3     then group_2=0;  if group =2      then group_2=1;
	if group=3     then group_4=0;  if group =4      then group_4=1;
	if group=3     then group_5=0;  if group =5      then group_5=1;

	if PRS_R_CD_Group=1 then  PRS_CD_2=0;if PRS_R_CD_Group=2 then PRS_CD_2=1;
	if PRS_R_UC_Group=1 then  PRS_UC_2=0;if PRS_R_UC_Group=2 then PRS_UC_2=1;

	if PRS_R_CD_Group=1 then  PRS_CD_3=0;if PRS_R_CD_Group=3 then PRS_CD_3=1;
	if PRS_R_UC_Group=1 then  PRS_UC_3=0;if PRS_R_UC_Group=3 then PRS_UC_3=1;
	run;

	%let cat=Smoke_maternal Breastfed Sex Ethnic_group Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group;
	%let con=age eGFR;

	%let time0=CD_time_all@UC_time_all;
	%let status=CD_occ@UC_occ;
	%let dis0=CD@UC;
	%let PRS0=2@3;
	%let group0=1@2@4@5;

	options mprint;
	%macro inter(dat=,y=,time=,group=,PRS=);
	/*Addition Interaction*/
	%interaction(indat=&dat.,where=%str(),model="cox",outputor=1,or=or_&y._&PRS._&group.,
					var1=&group.,var1n=1,var2=&PRS.,var2n=1,by=,y=&y.,time=&time.,
					catvar=&cat., numvar=&con., outdat=reri_&y._&PRS._&group.);
	data or_&y._&PRS._&group.;set or_&y._&PRS._&group.;length model $20;model="&y.";PRS="&PRS.";TRAJ="&group.";order=&i.&j.&k.;run;
	data reri_&y._&PRS._&group.;set reri_&y._&PRS._&group.;length model $20;model="&y.";PRS="&PRS.";TRAJ="&group.";order=&i.&j.&k.;run;

	/*Multiplication Interaction*/
	ods output ModelANOVA=mult_&y._&PRS._&group.(where=(Effect="&group.*&PRS."));
	proc phreg data=&dat.;
	  class &group. &PRS. &cat./param=ref ref=first;
	  model &time.*&y.(0)=&group. | &PRS. &cat. &con./ rl;
	run;
	data mult_&y._&PRS._&group.;set mult_&y._&PRS._&group.;length model $20;model="&y.";PRS="&PRS.";TRAJ="&group.";order=&i.&j.&k.;run;

	%mend inter;

	%macro cyc;
	%do i=1 %to %sysfunc(countw(&time0,"@"));
		%let time=%scan(&time0,&i.,"@");
		%let outcome=%scan(&status,&i.,"@");
		%let dis=%scan(&dis0,&i.,"@");

		%do j=1 %to %sysfunc(countw(&PRS0,"@"));;
			%let PRS_Group=PRS_&dis._%scan(&PRS0,&j.,"@");

			%do k=1 %to %sysfunc(countw(&group0,"@"));;
			%let GROUP_traj=group_%scan(&group0,&k.,"@");

			%put ===  i=&i. time=&time. outcome=&outcome. dis=&dis j=&j prs=&PRS_Group  k=&k traj=&group_traj   ===;
			%put --------------------------------------------------------------------------------------------------;

			%inter(dat=traj1,y=&outcome.,time=&time.,group=&GROUP_traj.,PRS=&PRS_Group.);
			%end;
		%end;
	%end;
	%mend cyc;
	%cyc;


/*7. Inverse Probability Weighting*/
	/* Step 1: Create a selection indicator variable */
	data traj;set traj;
	if group=. then selected=0;else selected=1;
	run;

	%let cat=Smoke_maternal Breastfed Sex Ethnic_group Education Income TDI_R_Group Smoke Drink Act_group HDS Sleep_duration hypertension t2d_inc non_HDL_group;
	%let con=age eGFR;

	/* Step 2: Use logistic regression to estimate selection probabilities (propensity scores)  */
	proc logistic data=traj descending;
	    class Sex / param=ref ref=first; 
	    model selected(event='1') = age Sex;
	    output out=ps_model p=propensity_score; 
	run;

	proc sql noprint;
	    select count(*), sum(selected)
	    into :total_n, :selected_n
	    from traj;
	quit;
	%put &total_n &selected_n;

	/* Step 3: Calculate inverse probability weights and handle extreme values  */
	data weighted_data;
	    set ps_model;
	    if selected = 1 then do;
	        ipw = 1 / propensity_score; 
	        /* Truncation processing: Avoids extreme weights from affecting the robustness of the results */
	        if ipw > 10 then ipw = 10; 
	    end;
	    else ipw = .; /* Those not selected do not participate in subsequent weighted analysis */
	run;

	/* Step 4: Apply weights in the Cox proportional hazards model for sensitivity analysis */
	/*model 1*/
	proc phreg data=weighted_data;
	    weight ipw;
		class group(ref="3") PRS_R_CD_Group sex;
	    model CD_time_all * CD_occ(0) = group PRS_R_CD_Group Age sex/ rl;
	run;

	proc phreg data=weighted_data;
	    weight ipw;
		class group(ref="3") PRS_R_UC_Group sex;
	    model UC_time_all * UC_occ(0) = group PRS_R_UC_Group Age sex/ rl;
	run;

	/*model 2*/
	proc phreg data=weighted_data;
	    weight ipw;
		class group(ref="3") PRS_R_CD_Group &cat.;
	    model CD_time_all * CD_occ(0) = group PRS_R_CD_Group &con. &cat./ rl;
	run;

	proc phreg data=weighted_data;
	    weight ipw;
		class group(ref="3") &cat. PRS_R_UC_Group ;
	    model UC_time_all * UC_occ(0) = group PRS_R_UC_Group &con. &cat. / rl;
	run;

