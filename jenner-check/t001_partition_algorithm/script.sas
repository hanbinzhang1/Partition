*--The main objective of this piece of code was to 
combine summer and winter codes together, in other words, to incoporate
the small-increase/decrease peak censoring in the algorithm--*;

data methodo.AIRLESS;
	input home $ season $ In_pm25 Out_pm25 mion hour day month year min;
	datalines;
R008 Summer 5.34 8.65 0 10 5 6 2019 0
R008 Summer 5.65 9.30 0 10 5 6 2019 2
R008 Summer 5.81 9.07 0 10 5 6 2019 4
R008 Summer 5.38 8.12 0 10 5 6 2019 6
R008 Summer 5.28 8.07 0 10 5 6 2019 8
R008 Summer 4.97 8.14 0 10 5 6 2019 10
R008 Summer 6.14 8.85 0 10 5 6 2019 12
R008 Summer 5.17 8.25 0 10 5 6 2019 14
R008 Summer 6.50 9.25 0 10 5 6 2019 15
R008 Summer 5.89 9.15 0 10 5 6 2019 17
R008 Summer 6.02 9.95 0 10 5 6 2019 19
R008 Summer 6.12 9.72 0 10 5 6 2019 21
R008 Summer 5.09 8.29 0 10 5 6 2019 23
R008 Summer 5.99 8.62 0 10 5 6 2019 25
R008 Summer 5.60 8.36 0 10 5 6 2019 27
R008 Summer 5.94 9.28 0 10 5 6 2019 29
R008 Summer 9.12 15.10 0 10 5 6 2019 30
R008 Summer 8.68 14.12 0 10 5 6 2019 32
R008 Summer 9.64 15.36 0 10 5 6 2019 34
R008 Summer 9.36 14.63 0 10 5 6 2019 36
R008 Summer 9.24 14.91 0 10 5 6 2019 38
R008 Summer 10.05 15.59 0 10 5 6 2019 40
R008 Summer 9.27 14.49 0 10 5 6 2019 42
R008 Summer 9.91 15.05 0 10 5 6 2019 44
R008 Summer 9.56 15.46 0 10 5 6 2019 45
R008 Summer 9.69 15.96 0 10 5 6 2019 47
R008 Summer 9.66 14.84 0 10 5 6 2019 49
R008 Summer 9.07 14.30 0 10 5 6 2019 51
R008 Summer 9.12 14.08 0 10 5 6 2019 53
R008 Summer 9.89 15.53 0 10 5 6 2019 55
R008 Summer 9.76 15.75 0 10 5 6 2019 57
R008 Summer 9.83 15.39 0 10 5 6 2019 59
R008 Summer 19.95 9.16 0 11 5 6 2019 0
R008 Summer 20.75 9.68 0 11 5 6 2019 2
R008 Summer 20.03 8.95 0 11 5 6 2019 4
R008 Summer 19.57 8.12 0 11 5 6 2019 6
R008 Summer 20.57 9.29 0 11 5 6 2019 8
R008 Summer 20.07 9.64 0 11 5 6 2019 10
R008 Summer 19.93 8.77 0 11 5 6 2019 12
R008 Summer 19.29 8.05 0 11 5 6 2019 14
R008 Summer 5.12 8.34 0 11 5 6 2019 15
R008 Summer 5.64 8.12 0 11 5 6 2019 17
R008 Summer 5.20 8.26 0 11 5 6 2019 19
R008 Summer 6.14 8.78 0 11 5 6 2019 21
R008 Summer 5.35 8.16 0 11 5 6 2019 23
R008 Summer 6.34 9.10 0 11 5 6 2019 25
R008 Summer 6.65 9.64 0 11 5 6 2019 27
R008 Summer 5.55 8.56 0 11 5 6 2019 29
U010 Summer 8.51 12.72 0 10 5 6 2019 0
U010 Summer 8.50 13.92 0 10 5 6 2019 2
U010 Summer 7.64 12.35 0 10 5 6 2019 4
U010 Summer 7.96 12.47 0 10 5 6 2019 6
U010 Summer 8.17 13.18 0 10 5 6 2019 8
U010 Summer 7.62 12.01 0 10 5 6 2019 10
U010 Summer 8.21 12.74 0 10 5 6 2019 12
U010 Summer 9.03 13.91 0 10 5 6 2019 14
U010 Summer 8.44 13.03 0 10 5 6 2019 15
U010 Summer 8.07 13.35 0 10 5 6 2019 17
U010 Summer 9.06 13.80 0 10 5 6 2019 19
U010 Summer 9.05 13.75 0 10 5 6 2019 21
U010 Summer 8.07 12.78 0 10 5 6 2019 23
U010 Summer 7.96 12.21 0 10 5 6 2019 25
U010 Summer 7.34 12.12 0 10 5 6 2019 27
U010 Summer 7.61 12.42 0 10 5 6 2019 29
U010 Summer 11.26 18.68 0 10 5 6 2019 30
U010 Summer 10.95 18.00 0 10 5 6 2019 32
U010 Summer 11.29 18.20 0 10 5 6 2019 34
U010 Summer 11.70 18.05 0 10 5 6 2019 36
U010 Summer 11.69 19.23 0 10 5 6 2019 38
U010 Summer 11.45 18.50 0 10 5 6 2019 40
U010 Summer 11.36 18.73 0 10 5 6 2019 42
U010 Summer 12.81 19.70 0 10 5 6 2019 44
U010 Summer 11.84 18.93 0 10 5 6 2019 45
U010 Summer 11.01 18.17 0 10 5 6 2019 47
U010 Summer 11.48 18.69 0 10 5 6 2019 49
U010 Summer 11.96 19.66 0 10 5 6 2019 51
U010 Summer 11.78 18.05 0 10 5 6 2019 53
U010 Summer 11.58 19.06 0 10 5 6 2019 55
U010 Summer 11.48 19.09 0 10 5 6 2019 57
U010 Summer 12.41 19.06 0 10 5 6 2019 59
U010 Summer 22.93 13.73 0 11 5 6 2019 0
U010 Summer 21.88 12.52 0 11 5 6 2019 2
U010 Summer 22.17 12.33 0 11 5 6 2019 4
U010 Summer 22.62 13.07 0 11 5 6 2019 6
U010 Summer 21.82 12.66 0 11 5 6 2019 8
U010 Summer 23.16 13.62 0 11 5 6 2019 10
U010 Summer 23.03 13.71 0 11 5 6 2019 12
U010 Summer 22.92 13.64 0 11 5 6 2019 14
U010 Summer 7.99 12.45 0 11 5 6 2019 15
U010 Summer 7.66 12.71 0 11 5 6 2019 17
U010 Summer 7.51 12.06 0 11 5 6 2019 19
U010 Summer 8.20 12.52 0 11 5 6 2019 21
U010 Summer 8.80 13.91 0 11 5 6 2019 23
U010 Summer 9.31 13.87 0 11 5 6 2019 25
U010 Summer 8.71 13.91 0 11 5 6 2019 27
U010 Summer 7.69 12.44 0 11 5 6 2019 29
;
run;

data methodo.ro;
	set methodo.AIRLESS;
	date=mdy(month,day,year);
	time=hms(hour,min,0);
	datetime = dhms(date,hour,min,0);
	mydatetime = round(datetime,60*15);
	format date mmddyy. time time. datetime datetime. mydatetime datetime.;
	drop month day year hour min;
/*	if season = "Summer" then delete;*/
run;

proc sort data = methodo.ro; by home mydatetime season; run;

proc summary data = methodo.ro; by home mydatetime season;
var In_pm25 Out_pm25;
output out = methodo.thirty mean = in out;
run;

data methodo.new;
	set methodo.thirty;
	if _FREQ_ > 7;
	drop _TYPE_ _FREQ_;
	if in = . or out = . then delete;
	if in < 0 or out < 0 then delete;
	home_season = (trim(home))||"_"||season;
run;

proc sort data = methodo.new; by home_season mydatetime; run;

proc export data=methodo.new
    outfile='AIRLESS_RO_15min_sas_to_r.csv'
    dbms=csv
    replace;
run;

data methodo.censor; 
	set methodo.new; by home_season;

	mytime = timepart(mydatetime);
	format mytime time.;

	if mytime - lag(mytime) = (60*15) and home_season = lag(home_season) then no_gap = 1;
	if mytime = hms(0,0,0) and lag(mytime) = hms(23,45,0) and home_season = lag(home_season) 
	then no_gap = 1;
	
	*--sort out the preparation for lag and lead--*;
	
	prev_in = lag(in);
	prev_out = lag(out);
    prev2_out = lag2(out); 
    
	if eof1=0 then
    set methodo.new (firstobs=2 keep=in rename=(in=in_lead1)) end=eof1;
    else in_lead1=.;
    if eof1=0 then
    set methodo.new (firstobs=2 keep=out rename=(out=out_lead1)) end=eof1;
    else out_lead1=.;
    
    if eof2=0 then
    set methodo.new (firstobs=3 keep=in rename=(in=in_lead2)) end=eof2;
    else in_lead2=.;
    if eof2=0 then
    set methodo.new (firstobs=3 keep=out rename=(out=out_lead2)) end=eof2;
    else out_lead2=.;  
    
    if eof3=0 then
    set methodo.new (firstobs=4 keep=in rename=(in=in_lead3)) end=eof3;
    else in_lead3=.;
    if eof3=0 then
    set methodo.new (firstobs=4 keep=out rename=(out=out_lead3)) end=eof3;
    else out_lead3=.;  
    
    if eof4=0 then
    set methodo.new (firstobs=5 keep=in rename=(in=in_lead4)) end=eof4;
    else in_lead4=.;
    if eof3=0 then
    set methodo.new (firstobs=5 keep=out rename=(out=out_lead4)) end=eof4;
    else out_lead4=.;        

	if no_gap~=1 then prev_in = . and prev_out = . and in_lead1 = .
	and out_lead1 = . and in_lead2 = . and out_lead2 = . and
	in_lead3 = . and out_lead3 = . and in_lead4 = . and out_lead4 = .;   
	
	if first.home_season=1 then prev_in = . and prev_out = .; 
	
	if last.home_season=1 then in_lead1 = . and out_lead1 = . and in_lead2 = . and out_lead2 = . 
	and in_lead3 = . and out_lead3 = . and in_lead4 = . and out_lead4 = .; 
	
	if lag(last.home_season)=1 then in_lead2 = . and out_lead2 = . and
	in_lead3 = . and out_lead3 = . and in_lead4 = . and out_lead4 = .; 
	
	if lag2(last.home_season)=1 then in_lead3 = . and out_lead3 = . and 
	in_lead4 = . and out_lead4 = .; 
	
	if eof1=0 then
    set methodo.new (firstobs=2 keep=home_season rename=(home_season=home_season_lead1)) end=eof1;
    else home_season_lead1=.;
    
    if eof2=0 then
    set methodo.new (firstobs=3 keep=home_season rename=(home_season=home_season_lead2)) end=eof2;
    else home_season_lead2=.; 
    
    if eof2=0 then
    set methodo.new (firstobs=4 keep=home_season rename=(home_season=home_season_lead3)) end=eof2;
    else home_season_lead3=.;
    
    if eof2=0 then
    set methodo.new (firstobs=5 keep=home_season rename=(home_season=home_season_lead4)) end=eof2;
    else home_season_lead4=.;
	
*------------------correct time lag effect--------------------;	

	if first.home_season=1 then prev_in = .;
	if first.home_season=1 then prev_out = .; 
	if first.home_season=1 then prev2_out = .;
	
	if last.home_season=1 then in_lead1 = .;
	if last.home_season=1 then out_lead1 = .; 
	if last.home_season=1 then out_lead2 = .;
	if last.home_season=1 then out_lead3 = .;  
	if last.home_season=1 then out_lead4 = .; 

	if home_season_lead2 ne home_season then out_lead2 = .;
	if home_season_lead2 ne home_season then out_lead3 = .;  
	if home_season_lead2 ne home_season then out_lead4 = .; 
    if home_season_lead3 ne home_season then out_lead3 = .;
    if home_season_lead3 ne home_season then out_lead4 = .;
    if home_season_lead4 ne home_season then out_lead4 = .;  

*-----------only correct lag effect when plotting ambient-------------------;		
	if home_season = 'R008_Summer' then out = prev_out; 
	if home_season = 'R161_Winter' then out = out_lead4;
	if home_season = 'R162_Winter' then out = out_lead2;
	if home_season = 'U010_Summer' then out = out_lead2; 	
	if home_season = 'U097_Summer' then out = out_lead3; 
    if home_season = 'U101_Winter' then out = out_lead4;
    if home_season = 'U107_Summer' then out = out_lead1;
/*     if home_season = 'U117_Summer' then out = out_lead3; */
    if home_season = 'U163_Summer' then out = out_lead3;
    if home_season = 'U170_Winter' then out = out_lead2;   
	
    *------------------The original method (just for plot)--------------------;
	if in>(1.5*prev_in) & in-prev_in> 4 & out<=(1.5*prev_out) then original = 1;
	if no_gap = . or last.home_season=1 then original =.;
	
    *------------------identify the "rising edge" of large peaks--------------------;
	if in>(1.5*prev_in) & in-prev_in> 4 then injump=1;
	if out>(1.5*prev_out) and in<out then outjump = 1;	
		
    *--------------classify the "continue rising" points after large peaks----------------*;	
	retain injump2; 
	if injump = 1 and outjump = . then injump2 = 1;
	if in < prev_in and no_gap = 1 then injump2 =.;
	if no_gap = . or last.home_season=1 then injump2 =.;
	
	if injump = 1 or injump2 = 1 then injump_either = 1;
	if injump_either = 1 & outjump = . then rising_edge = 1;
	if no_gap = . or last.home_season=1 then rising_edge = .;

	*------------------identify the "falling edge" of large peaks--------------------;
	if in<(0.8*prev_in) then infall=1; 
	if out<(0.8*prev_out) and in<out then outfall = 1; 

	*-------------classify the "continue falling" points after large peaks--------------;	
	retain infall2; 
	if infall = 1 and outfall = . then infall2 = 1;
	if prev_in < in and in-out<0 then infall2 = .;
	if no_gap = . or last.home_season=1 then infall2 =.;
	   
	if infall = 1 or infall2 = 1 then infall_either = 1;
	if infall_either = 1 & outfall = . then falling_edge = 1;
	if no_gap = . or last.home_season=1 then falling_edge =.;
	
	*-------------------Add absolute threshold---------------------*;
    if (in_lead1-out_lead1>13.5 and in_lead2-out_lead2>9 and in_lead3-out_lead3>6
    and in-out>0) or (lag(in)-lag(out)>13.5 and lag2(in)-lag2(out)>9 and lag3(in)-lag3(out)>6) 
    and in-out>0 then absolute = 1; 
    if no_gap = . or last.home_season=1 then absolute =.;
	
	*--------------taking out the lag effect in rising_edge---------------;		
	if rising_edge = 1 & in<out & (prev_out/lag2(out) >1.25 or lag2(out)/lag3(out) >1.25 
	or lag3(out)/lag4(out) > 1.25)
	then rising_edge = .;
	
	*--------------define event for falling edge misclassification correction
	here abosolute was regarded to be error-free hence no correction needed---------------;	
	if rising_edge = 1 or absolute = 1 then event = 1; 
	if no_gap = . or last.home_season=1 then event =.;	
	
	*--------------taking out the lag effect on the falling_edge---------------;	
	if falling_edge = 1 & in<1.5*out     
	and lag3(event) ^=1 and lag4(event) ^=1 and lag5(event) ^=1 
	and lag6(event) ^=1 and lag7(event) ^=1 and lag8(event) ^=1 
	and lag9(event) ^=1 and lag10(event) ^=1
	then not_falling_edge = 1;
	if no_gap = . or last.home_season = 1 then not_falling_edge = .;
	
	*------------------excluding/identifying the lagged out-generated indoor peaks-------------;
	if (lag5(out)>1.5*lag5(in) or lag4(out)>1.5*lag4(in) or lag3(out)>1.5*lag3(in) 
	or lag2(out)>1.5*lag2(in) or prev_out>1.5*prev_in) and falling_edge=1 
	and -0.5<((in_lead1/out_lead1)-(in/out))<0.5 
	and -0.5<((in_lead2/out_lead2)-(in_lead1/out_lead1))<0.5
	and in-out>0 then false_positive=1;
	if no_gap = . or last.home_season = 1 then false_positive =.;
	
	*---classify the "continue lagging" points after identified out-generated indoor peaks---;	
	retain false_positive2; 
	if false_positive = 1 then false_positive2 = 1;
	if prev_in < in then false_positive2 = .;
	if no_gap = . or last.home_season = 1 then false_positive2 =.;
	     
    *----censor the selected data -----;
	if original = 1 or rising_edge = 1  or falling_edge = 1 
	or absolute = 1 then censor = 1;	
    
	*----solve misclassification here for different plot purposes -----;
    if false_positive =1 or 
    false_positive2 = 1 or not_falling_edge = 1 then censor =.;
    
    *----Get rid of unknown ---;
    if censor ne 1 and in-out>0 then unknown = 1; 
    if censor ne 1 and unknown ne 1 and in > 300 then influence = 1; 
    *--could add: for each home_season, unknown > Q3+IQR then unknown = . and censor = 1 ---;   

*keep home_season mytime mydatetime in out amb censor;
run;

****when using residential outdoor;
/* data check; */
/* 	set censor; */
/* 	if censor = 1 then indoor_origin = in; */
/* 	if unknown = 1 then unknown = 1; */
/* run; */

****when using ambient;
data methodo.check;
	set methodo.censor;
	by home_season mydatetime; 
	if original = 1 then original_method = in;
	if rising_edge = 1 and not_rising_edge = . then rising_edgept = in;
	if rising_edge = 1 and original ne 1 then new_rising = in;
	if absolute = 1 then absolutept = in;
	if falling_edge =1 and false_positive =. and false_positive2 = . 
    and not_falling_edge = . then true_falling = 1;
	if absolute = 1 and original ne 1 and rising_edge ne 1 and
	falling_edge ne 1 and true_falling ne 1 then new_absolute = in;
	if falling_edge = 1 then falling_edgept = in;
	if falling_edge = 1 and not_falling_edge = . and false_positive = .
	and false_positive2 = . then new_falling = in;
	if false_positive = 1 then false_positivept = in; 
	if false_positive2 = 1 then false_positive2pt = in;
	if not_rising_edge = 1 then not_rising_edgept = in; 
	if not_falling_edge = 1 then not_falling_edgept = in;
	if unknown = 1 then UnOrigin = in;
run;

Data methodo.Inorigin (rename=(in=Inorigin out=out1))
     methodo.Outorigin(rename=(in=Outorigin out=out2));
     set methodo.censor;
     IF censor = '1' and unknown = '.' THEN OUTPUT methodo.Inorigin; 
        ELSE IF censor = '.' and unknown = '.' THEN OUTPUT methodo.Outorigin; 
RUN;

PROC TABULATE DATA = methodo.censor; 
   CLASS home_season;
   VAR in out;
   TABLE home_season ALL, (in Out) * (N MEAN STD); 
   TITLE 'Summary statistics'; 
ODS OUTPUT Table = methodo.tabout0;
RUN; 
PROC SORT DATA = methodo.tabout0; 
  BY home_season;
RUN;

PROC TABULATE DATA = methodo.Inorigin; 
   CLASS home_season;
   VAR Inorigin out1;
   TABLE home_season ALL, (Inorigin Out1) * (N MEAN STD); 
   TITLE 'Summary statistics'; 
ODS OUTPUT Table = methodo.tabout1;
RUN; 
PROC SORT DATA = methodo.tabout1; 
  BY home_season;
RUN;

PROC TABULATE DATA = methodo.Outorigin; 
   CLASS home_season;
   VAR Outorigin out2;
   TABLE home_season ALL, (Outorigin Out2) * (N MEAN STD); 
   TITLE 'Summary statistics'; 
ODS OUTPUT Table = methodo.tabout2;
RUN; 
PROC SORT DATA = methodo.tabout2; 
  BY home_season;
RUN;

Data methodo.Unknown(rename=(in=UnOrigin out=out3));
     set methodo.censor; 
     If unknown = '1' THEN OUTPUT methodo.Unknown;
Run; 

PROC TABULATE DATA = methodo.Unknown; 
   CLASS home_season;
   VAR UnOrigin out3;
   TABLE home_season ALL, (UnOrigin Out3) * (N MEAN STD); 
   TITLE 'Summary statistics'; 
ODS OUTPUT Table = methodo.tabout5;
RUN; 
PROC SORT DATA = methodo.tabout5; 
  BY home_season;
RUN;

Data methodo.Influence(rename=(in=InfOrigin out=out4));
     set methodo.censor; 
     IF Influence = '1' THEN OUTPUT methodo.Influence;
Run; 

*only run this if there are influential data points;
/* PROC TABULATE DATA = Influence;  */
/*    CLASS home_season; */
/*    VAR InfOrigin out4; */
/*    TABLE home_season ALL, (InfOrigin Out4) * (N MEAN STD);  */
/*    TITLE 'Summary statistics';  */
/* ODS OUTPUT Table = tabout6; */
/* RUN;  */
/*  */
/* PROC SORT DATA = tabout6;  */
/*   BY home_season; */
/* RUN; */
ODS PDF FILE = 'Series.pdf';
proc sgplot data = methodo.check; by home_season;
    SERIES X = mydatetime Y = in / lineattrs=(color=green);
    SERIES X = mydatetime Y = out / lineattrs=(color=brown); 
    *SERIES X = mydatetime Y = amb / lineattrs=(color=black);
    SCATTER X = mydatetime Y = original_method 
    / MARKERATTRS= (symbol=circle color=black size = 6pt);
    SCATTER X = mydatetime Y = new_rising 
    / MARKERATTRS= (symbol=circlefilled color=red size = 6pt);
    SCATTER X = mydatetime Y = new_falling 
    / MARKERATTRS= (symbol=circlefilled color=blue size = 6pt);
    SCATTER X = mydatetime Y = new_absolute 
    / MARKERATTRS= (symbol=circlefilled color=purple size = 6pt);
    SCATTER X = mydatetime Y = UnOrigin/legendlabel= "unknown_origin" 
    MARKERATTRS= (symbol=circlefilled color=yellow size = 4pt);
    XAXIS LABEL = ' ' labelattrs=(size = 14)valueattrs = (size=20pt);
    YAXIS LABEL ="PM2.5 (ug/m3)";
    YAXIS LABEL ="PM2.5 (ug/m3)" VALUES = (0 TO 80 BY 20)valueattrs = (size=20pt);
    TITLE ' ';
    run; 


/* proc sgplot data = check; by home_season; */
/*     SERIES X = mydatetime Y = in / lineattrs=(color=green); */
/*     SERIES X = mydatetime Y = out / lineattrs=(color=brown);  */
/*     *SERIES X = mydatetime Y = amb / lineattrs=(color=black); */
/*     SCATTER X = mydatetime Y = originalpt 
/ MARKERATTRS= (symbol=circle color=yellow size = 10pt); */
/*     SCATTER X = mydatetime Y = rising_edgept 
/ MARKERATTRS= (symbol=circlefilled color=black size = 4pt); */
/*     SCATTER X = mydatetime Y = absolutept 
/ MARKERATTRS= (symbol=ciclefilled color=purple size = 5pt); */
/*     SCATTER X = mydatetime Y = falling_edgept 
/ MARKERATTRS= (symbol=circle color=black size = 6pt); */
/*     SCATTER X = mydatetime Y = not_rising_edgept 
/ MARKERATTRS= (symbol=square color=purple size = 8pt); */
/*     SCATTER X = mydatetime Y = not_falling_edgept 
/ MARKERATTRS= (symbol=square color=red size = 10pt); */
/*     SCATTER X = mydatetime Y = false_positivept 
/ MARKERATTRS= (symbol=diamond color=green size = 8pt); */
/*     SCATTER X = mydatetime Y = false_positive2pt 
/ MARKERATTRS= (symbol=triangle color=green size = 8pt); */
/*     SCATTER X = mydatetime Y = UnOrigin/legendlabel= "unknown_origin"  */
/*     MARKERATTRS= (symbol=circlefilled color=blue size = 3pt); */
/*     XAXIS LABEL = ' '; */
/*     YAXIS LABEL ="PM2.5 (Âµg/m3)"; */
/*     TITLE ' '; */
/*     run;  */

data methodo.calculate;
	set methodo.censor;
	if in =. or out = . then delete;

	if mydatetime - lag(mydatetime) = (60*15) and home_season = lag(home_season) then no_gap = 1;
	if mytime = hms(0,0,0) and lag(mytime) = hms(23,45,0) and home_season = lag(home_season) 
	then no_gap = 1;

	prev_in = lag(in);
	if no_gap~=1 then prev_in = .;

	if censor = 1 then do;
		prev_in = .;
	end;
	
    if unknown = 1 then do;
	   prev_in = .; 
	end;
	
	if influence = 1 then do; 
	   prev_in = .;
	end;
	
	*keep home_season in out prev_in mydatetime day delta_in no_gap;
run;

