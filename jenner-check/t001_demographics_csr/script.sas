/* mock stand-in for projectdemog.xlsx (30 rows) so the report logic below runs as written */
data demog;
	input id month day year gender race trt diagdt :yymmdd10.;
	format diagdt date9.;
	datalines;
1 3 13 1981 1 1 1 2020-09-11
2 10 2 1986 1 1 0 2020-02-16
3 2 8 1993 1 5 1 2020-07-10
4 4 21 1955 1 5 0 2020-07-10
5 1 18 1968 1 3 1 2020-07-12
6 10 10 1955 1 1 0 2020-04-15
7 9 23 1952 1 5 1 2020-01-19
8 8 22 1966 2 3 0 2020-08-19
9 6 10 1998 1 2 1 2020-04-11
10 9 16 1978 2 4 0 2020-05-19
11 2 17 1949 2 2 1 2020-06-12
12 7 2 2002 1 5 0 2020-06-15
13 10 16 1984 2 1 1 2020-02-14
14 12 22 2000 1 1 0 2020-05-19
15 5 23 1997 2 3 1 2020-01-17
16 3 20 1985 1 4 0 2020-01-13
17 3 24 1976 1 4 1 2020-07-17
18 3 15 1950 2 5 0 2020-05-12
19 9 9 1995 2 3 1 2020-07-13
20 2 6 1959 1 2 0 2020-04-10
21 10 6 2002 2 3 1 2020-01-12
22 9 12 1993 2 2 0 2020-09-19
23 8 28 1946 2 4 1 2020-07-16
24 8 21 1953 2 1 0 2020-04-11
25 8 6 1966 1 3 1 2020-01-11
26 10 5 1940 1 3 0 2020-01-11
27 10 13 1966 1 3 1 2020-06-19
28 8 4 1986 1 4 0 2020-08-17
29 5 3 2001 1 1 1 2020-06-14
30 12 6 2001 1 2 0 2020-09-15
;
run;

/*Section 1: Summary stats for age*/

data demog1;
	set demog;
	format dob1 date9.;
	/*creating a new variable for date of birth*/
	
	dob=compress(cat(month,'/', day,'/', year));
	dob1= input(dob, mmddyy10.);
	
	/*calculating the age of patients*/
	
	age = (diagdt-dob1)/365;
	
	output;
	trt=2;
	output;
run;


/*evaluating the statistical parameters for age */

proc sort data=demog1;
by trt;
run;

proc means data =demog1 noprint;
var age;
output out = agestats;
by trt;
run;

data agestats;
	set agestats;
	length value $10.;
	ord= 1;
	if _stat_ = 'N' then do; subord=1; value = strip(put(age, 8.));end;
	else if _stat_='MEAN' then do; subord =2; value =strip(put(age, 8.1));end;
	else if _stat_='STD' then do; subord=3; value = strip(put(age,8.2));end;
	else if _stat_ ='MIN' then do; subord=4; value =strip(put(age, 8.1));end;
	else if _stat_ ='MAX' then do; subord = 5; value =strip(put(age, 8.1));end;
	
	
	rename _stat_= stat;
	drop _type_ _freq_ age;
	
run;

/* AGE group*/

proc format;
	value age_group
	low - 18 = "<= 18 years"
	18 - 65 = "18 to 65 years"
	65 - high = "> 65 years";
run;


data demogage;
	set demog1;
	age_group = put(age, age_group.);
run;

proc freq data=demogage noprint ;
table trt*age_group / outpct out = agegroupstats;

run;


data agegroupstats;
	set agegroupstats;
	value = cat(count, ' (', strip(put(round(pct_row,.1),8.1)),'%)');
	ord =2;
	if age_group = '<= 18 years' then subord=1;
	else if age_group = '18 to 65 years' then subord = 2;
	else subord = 3;
	
rename age_group= stat;
drop count percent pct_col pct_row;
run;


/* obtaining the statistical parameters for gender*/

proc format;
value genfmt
1='Male'
2='Female'
;
run;

data demog2;
	set demog1;
	sex = put(gender, genfmt.);
run;

proc freq data=demog2 noprint ;
table trt*sex / outpct out = genderstats;

run;


data genderstats;
	set genderstats;
	value = cat(count, ' (', strip(put(round(pct_row,.1),8.1)),'%)');
	ord =3;
	if sex = 'Male' then subord=1;
	else subord = 2;
	
rename sex= stat;
drop count percent pct_col pct_row;
run;


/*obtain statistical parameters for race*/
proc format;
value racefmt
1='White'
2='Black'
3='Hispanic'
4='Asian'
5='Other'
;
run;

data demog3;
	set demog2;
	racec = put(race, racefmt.);
run;

proc freq data= demog3 noprint;
table trt*racec  / outpct out = racestats;
run;

data racestats;
	set racestats;
	value = cat(count, ' (', strip(put(round(pct_row,.1),8.1)), '%)');
	ord =4;
	if racec='Asian' then subord =1;
	else if racec='Black' then subord=2;
	else if racec='Hispanic' then subord=3;
	else if racec='White' then subord=4;
	else if racec='Other' then subord=5;
rename racec = stat;
drop count percent pct_row pct_col; 
run;


/*appending all stats together*/
data allstats;
	set agestats agegroupstats genderstats racestats;
run;

/*transposing data by treatment groups*/

proc sort data = allstats;
by ord subord stat;
run;

proc transpose data =allstats out =t_allstats prefix =_;
var value;
id trt;
by ord subord stat; 
run;


data final;
length stat $30.;
	 set t_allstats;
	 by ord subord;
	 output;
	 if first.ord then do;
	 	if ord=1 then stat='Age (years)';
	 	if ord =2 then stat = 'Age Groups';
	 	if ord =3 then stat = 'Gender';
	 	if ord=4 then stat = 'Race';
	 	subord=0;
	 	_0='';
	 	_1='';
	 	_2='';
	 output;
	end;
	 
proc sort data=final;
by ord subord;
run;

 
proc sql noprint;
select count(*) into :placebo from demog1 where trt=0;
select count(*) into :active from demog1 where trt=1;
select count(*) into :total from demog1 where trt=2;
quit;

/*removing the leading space in each macro variable*/
%let placebo =&placebo;
%let active =&active;
%let total = &total;

/*constructing the final report*/

title 'Table 1.1';
title2 'Demographic and Baseline Characteristics by Treatment Group';
title3 'Randomized Population';
footnote 'Note: Percentages are based on the number of non-missing values in each treatment group.';

proc report data = final split ='|';
columns ord subord stat _0 _1 _2;
define ord/ noprint order;
define subord/ noprint order;
define stat / display width =50 "" ;
define _0 / display width =30 "Placebo| (N=&placebo)";
define _1/ display width =30 "Active Treatment| (N=&active)";
define _2 / display width =30 "All Patients| (N=&total)";
run;







