*** econ5813pa3.do ***
*** ------------------------------- ***
*** Created by Mark Steininger ***
***************************************
********************************************************
*** This program creates variables and estimates ***
*** regressions for ECON 5813 Project Assignment #3 ***
********************************************************
**************************
*** Begin the log file ***
**************************
capture log close
log using econ5813pa3_IPUMS_EXTRACT.log, replace
set more off
set linesize 255
set varabbrev off

*************************************************
*** Load the ACS data (2010 - 2024) ***
*** ----------------------------------------- ***
*** Downloaded from https://usa.ipums.org/usa ***
*************************************************
clear all
use ./econ5813_acs_d1.dta
describe, short

****************************************************
*** Check that the data is correct ***
*** -------------------------------------------- ***
*** Modify this to be consistent with your data. ***
*** Add additional data integrity checks as you ***
*** think of them. ***
****************************************************
* Data includes years 2010 through 2024
tab year, missing
assert inrange(year,2010,2024)==1 & r(r)==15

* Data includes individuals between the ages of 25 and 59
tab age, missing
assert inrange(age,25,59)==1
* Data includes individuals who are employed
tab empstat, missing
assert empstat==1

********************************************************************************
*** Limit sample to specific occupations                                    ***
*** Occupations: Logisticians, and Shipping, Receiving, and Traffic Clerks   ***
********************************************************************************
keep if occ==0700 | occ==5610
describe, short

*** Female Variable ***
generate female = 0
replace female = 1 if sex == 2
label variable female "Female Dummy Variable"

*** Schoolyr Variable ***
gen float schoolyr = 0
replace schoolyr = 2.5 if educd<=17
replace schoolyr = 5.5 if educd>=20 & educd<=23
replace schoolyr = 7.5 if educd>=24 & educd<=26
replace schoolyr = 9 if educd==30
replace schoolyr = 10 if educd==40
replace schoolyr = 11 if educd==50
replace schoolyr = 12 if educd>=60 & educd<=64
replace schoolyr = 13 if educd>=65 & educd<=71
replace schoolyr = 14 if educd>=80 & educd<=90
replace schoolyr = 16 if educd>=100 & educd<=101
replace schoolyr = 18 if educd>=110 & educd<=115
replace schoolyr = 20 if educd==116

label variable schoolyr "School Year"
tab schoolyr
assert inrange(schoolyr,2.5,20)==1 & r(r)==12

*** Wage Variable ***
*** Recreate Weeks Worked for this Calculation***
generate weeksworked = .
replace weeksworked = 7 if wkswork2==1
replace weeksworked = 20 if wkswork2==2
replace weeksworked = 33 if wkswork2==3
replace weeksworked = 43.5 if wkswork2==4
replace weeksworked = 48.5 if wkswork2==5
replace weeksworked = 51 if wkswork2==6
label variable weeksworked "Weeks worked"
tab weeksworked, missing
assert inlist(weeksworked,7,20,33,43.5,48.5,51)==1 & r(r)==6

generate wage = 0
replace wage = incwage / (uhrswork * weeksworked)
label variable wage "Wage Calculation"

*** Education Category Vars ***
**all vals below HS diplomas**
gen byte elem = ((educd <= 61) | missing(educd))
** all vals with dimplomas or ged and some college**
gen byte hs = inrange(educd,63,71 )
** bachelors and associates**
gen byte college = (educd == 81 | educd == 101)
** masters and include other professional degrees**
gen byte ma = (educd == 114 | educd == 115)
gen byte phd = (educd == 116)

**assert check dummy vars**
assert elem+hs+college+ma+phd==1
gen byte educ_cat5 = 0
replace educ_cat5 = 1 if elem==1
replace educ_cat5 = 2 if hs==1
replace educ_cat5 = 3 if college==1
replace educ_cat5 = 4 if ma==1
replace educ_cat5 = 5 if phd==1
label variable educ_cat5 "Education Category"
#delimit ;
label define educ_cat5_lbl
0 "ERROR!"
1 "Elemtary School"
2 "High School"
3 "College"
4 "Masters Degree/Professional Degree"
5 "PhD";
#delimit cr
label values educ_cat5 educ_cat5_lbl
tab educ_cat5, missing
assert inlist(educ_cat5,1,2,3,4,5)==1 & r(r)==5

*** Race Vars ***
gen byte hisp = (hispand>=100 & hispand<=499)
label variable hisp "Hispanic"
**missing codes in the white range I've corrected here**
gen byte white = inrange(raced, 100, 199) & hisp==0
**missing codes in the black range for educd I've corrected**
gen byte black = inrange(raced, 200, 299) & hisp==0
gen byte indian = inrange(raced,300,399)==1 & hisp==0
gen byte asian = inrange(raced,400,699)==1 & hisp==0
gen byte other_race = inrange(raced,700,996) & hisp==0
label variable white "White"
label variable black "Black"
label variable indian "Indian"
label variable asian "Asian"
label variable other_race "Other Race"
**this assertion kept failing, I've corrected the ranges from the provided code**
assert white+hisp+black+asian+indian+other_race==1
gen byte race_cat6 = 0
replace race_cat6 = 1 if white==1
replace race_cat6 = 2 if hisp==1
replace race_cat6 = 3 if black==1
replace race_cat6 = 4 if asian==1
replace race_cat6 = 5 if indian==1
replace race_cat6 = 6 if other_race==1
label variable race_cat6 "Race Category (race is non-Hispanic)"
#delimit ;
label define race_cat6_lbl
0 "ERROR!"
1 "White"
2 "Hispanic"
3 "Black"
4 "Asian"
5 "Indian"
6 "Other race";
#delimit cr
label values race_cat6 race_cat6_lbl
tab race_cat6, missing
assert inlist(race_cat6,1,2,3,4,5,6)==1 & r(r)==6

*** Limit to 26+ weeks worked and 20-60 usual hours per week ***
keep if wkswork2 >= 3 & !missing(wkswork2)
keep if inrange(uhrswork, 20, 60)

*** tabulate classwkrd ***
tab classwkrd
*** Limit sample to wage and salary workers, exclude self-employed and unpaid family workers ***
*** keep private (22, 23) and government (25, 27, 28) ***
keep if inlist(classwkrd, 22, 23, 25, 27, 28)

*** summarize vars and look for outliers using 'detail' ***
summarize wage incwage uhrswork weeksworked, detail


*** lets drop some outliers now ***
*** wages of less than $5 per hour and more than $200 per hour help reduce the skewdness ***
count
keep if wage >= 5 & wage <= 250
count
*** only drops 1186 observations of our 70k***
sum wage, detail

*** skewdness of other vars looks much smaller ***
*** we already pruned uhrswork and weeksworked ***

******************
*** Question 1 ***
******************
*** Check years ***
assert inrange(year, 2010, 2024)==1

*** Check age ***
assert inrange(age, 25, 59)==1

*** Check Gender ***
assert inlist(female, 0, 1)==1

*** Check weeks worked ***
assert weeksworked >= 33

*** Check usual hours per week ***
assert inrange(uhrswork, 20, 60)==1

*** Check class of worker (wage and salary workers only) ***
assert inlist(classwkrd, 22, 23, 25, 27, 28)==1

*** Check race_cat6 ***
tab race_cat6, missing
assert inlist(race_cat6, 1, 2, 3, 4, 5, 6)==1 & r(r)==6

******************
*** Question 2 ***
******************
*** Check statfip, should be exactly 51 codes***
tab statefip, missing
assert inrange(statefip, 1, 56)==1 & r(r)==51

******************
*** Question 3 ***
******************
tabulate statefip year, missing

*** sample code ***
*** save temporarily ***
preserve
*** helper var ***
gen samplesize = 1
tabulate statefip year, missing
*** aggregates to unique state-year combo ***
collapse (count) samplesize (mean) age, by(statefip year)
*** stat panel data ***
tsset statefip year
*** assert no gaps ***
assert r(gaps) == 0
*** reset panel data ***
restore

*** same thing but now we're gonna make a missing cell ***
preserve
drop if statefip==8 & year==2012
tabulate statefip year, missing
gen samplesize = 1
collapse (count) samplesize (mean) age, by(statefip year)
tsset statefip year
*** assert 1 gap ***
assert r(gaps) == 1
restore

******************
*** Question 4 ***
******************
*** drop to 25-30 ***
tab age, missing
keep if inrange(age, 25, 30)
assert inrange(age,25,30)==1

*** new year16 var for year observation was 16 ***
*** lets take the observation year and subtract age and then add 16 ***
gen year16 = (year - age + 16)
label variable year16 "Year observation was 16"

*** since 2024 was the last year, and 2010 was the first  ***
*** and we've cut down to 25 and 30 year old observations ***
*** the oldest 16 year old observations would be 2010-30+16 = 1996 ***
*** the youngest 16 year old observations would be 2024-25+16 = 2015 ***
tab year16, missing
assert inrange(year16, 1996, 2015)==1
count

******************
*** Question 5 ***
******************
*** looks like regex style string matching to coerce strings to be 2 digits with a leading 0 ***
gen statefips = string(statefip,"%02.0f")
label variable statefips "State FIPS code (str)"
describe statefip statefips

******************
*** Question 6 ***
******************
#delimit ;
d,s;
merge m:1 statefips year16
          using BLS-State-Annual-Unemployment_1976-2017.dta,
          keep(1 3)
          keepusing(unemployment_rate);
d,s;
*** in the merge loop assert that each row is matched with code 3 ***
assert _merge==3;
drop _merge;
#delimit cr;
*** confirm the number of observations hasn't changed since Q4 ***
count

******************
*** Question 7 ***
******************
gen unemp_cat3 = .
label variable unemp_cat3 "Unemployment rate category"
replace unemp_cat3 = 1 if unemployment_rate < 4
replace unemp_cat3 = 2 if unemployment_rate >= 4 & unemployment_rate < 6
replace unemp_cat3 = 3 if unemployment_rate >= 6 & !missing(unemployment_rate)
label define unemp_cat3_lbl 1 "Less than 4%" 2 "4% to 5.9%" 3 "6% or more"
label values unemp_cat3 unemp_cat3_lbl
label values unemp_cat3 unemp_cat3_lbl

tab unemp_cat3, missing
assert inlist(unemp_cat3,1,2,3)==1 & r(r)==3

******************
*** Question 8 ***
******************

*** match the population data years (1996-2010) ***
keep if year16 >= 1996 & year16 <= 2010

*** transform the county data to state level ***
preserve
use "County_Population1996-2010.dta", clear
collapse (sum) population, by(statefip year)
save "State_Population_1996-2010.dta", replace
restore

*** merge with year16, rename variable to match ***
rename year survey_year
gen year = year16

*** merge in var from year file ***
#delimit ;
d,s;
merge m:1 statefip year 
          using "State_Population_1996-2010.dta", 
          keep(master match) 
          keepusing(population);
d,s;
assert _merge == 3;
drop _merge;
#delimit cr;

*** restore original name to avoid confusing myself later ***
drop year
rename survey_year year

*** population in tens of thousands ***
gen population10 = population / 10000
label variable population10 "State population in tens of thousands"

*** population of colorado in 2000 was 4,301,261 people on wikipedia, though number here looks larger ***
assert float(population10)==float(432.6921) if year16==2000 & statefip==8

******************
*** Question 9 ***
******************
tabstat wage age, by(race_cat6) stat(n mean semean min max) longstub columns(statistics)
tabstat wage age, by(race_cat6) stat(n mean semean min max) longstub columns(variables)
tabstat wage age, by(race_cat6) stat(n mean semean min max) longstub columns(statistics) format(%9.3g)

******************
*** Question 11 **
******************
#delimit ;
histogram unemployment_rate, 
    width(0.5) 
    start(2) 
    percent 
    ytitle("Percentage of Total") 
    xtitle("State Unemployment Rate") 
    xlabel(2(.5)8.5) 
    title("Distribution of State Unemployment Rates (1996-2010)");
#delimit cr;

******************
*** Question 12 **
******************

preserve
collapse (mean) unemployment_rate schoolyr wage, by(year16)

#delimit ;
twoway line  unemployment_rate year16,
    graphregion(color(white)) 
    bgcolor(white) 
    lcolor(navy) 
    lwidth(medium)
    title("Panel A: Average State Unemployment Rate") 
    ytitle("Unemployment Rate (%)") 
    xtitle("Year Turned 16")
    ylabel(, nogrid) 
    xlabel(, nogrid)
    name(PanelA, replace);

twoway line wage year16,
    graphregion(color(white)) 
    bgcolor(white) 
    lcolor(maroon) 
    lwidth(medium)
    title("Panel B: Average Wage") 
    ytitle("Wage ($)") 
    xtitle("Year Turned 16")
    ylabel(, nogrid) 
    xlabel(, nogrid)
    name(PanelB, replace);

graph combine PanelA PanelB, 
    col(1) 
    graphregion(color(white)) 
    name(Figure1, replace);

graph save Figure1 Econ5813PA3-Figure1.gph, replace;
#delimit cr;
restore

*********************
*** Question #13 ***
*** ------------- ***
*** Regressions ***
*********************
global rhs "i.age i.race_cat6 female population10"
* (Model 1) Baseline wage regression.
eststo : regress wage i.unemp_cat3 $rhs, ///
baselevels vce(cluster statefip)
estadd ysumm, mean
estadd local State_FE "No", replace
estadd local Year_FE "No", replace
test 2.unemp_cat3 3.unemp_cat3
* (Model 2) Add state fixed effects.
eststo : regress wage i.unemp_cat3 $rhs i.statefip, ///
                 baselevels vce(cluster statefip)
estadd ysumm, mean
estadd local State_FE "Yes", replace
estadd local Year_FE "No", replace
test 2.unemp_cat3 3.unemp_cat3
* (Model 3) Add state and birth-year fixed effects.
eststo : regress wage i.unemp_cat3 $rhs i.statefip i.year16, ///
                 baselevels vce(cluster statefip)
estadd ysumm, mean
estadd local State_FE "Yes", replace
estadd local Year_FE "Yes", replace
test 2.unemp_cat3 3.unemp_cat3
* (Model 4) Same as Model 3, except the dependent variable is switched to schoolyr.
eststo : regress schoolyr i.unemp_cat3 $rhs i.statefip i.year16, ///
    baselevels vce(cluster statefip)
estadd ysumm, mean
estadd local State_FE "Yes", replace
estadd local Year_FE "Yes", replace
test 2.unemp_cat3 3.unemp_cat3
**************************;
*** Output Regressions ***;
**************************;
#delimit ;
esttab using Econ5813pa3-Table1.csv,
replace label b(%9.3f) se(%9.3f) nogaps
drop(1.unemp_cat3 25.age 1.race_cat6 *.statefip *.year16)
title("Table 1: Wage regressions")
stats(State_FE Year_FE ymean r2 N,
label("State fixed effects"
"Year fixed effects"
"Mean of dependent variable"
"R-squared"
"Sample size") fmt(%9.3g));
#delimit cr;
eststo clear

******************
*** Question 15 **
******************
* (Model 3) Add state and birth-year fixed effects.
regress wage i.unemp_cat3 $rhs i.statefip i.year16, baselevels vce(cluster statefip)
*** joint significance test ***
test 2.unemp_cat3 3.unemp_cat3

******************
*** Question 17 **
******************
* (Model 4) Same as Model 3, except the dependent variable is switched to schoolyr.
regress schoolyr i.unemp_cat3 $rhs i.statefip i.year16, baselevels vce(cluster statefip)

******************
*** Question 19 **
******************
gen birthyear = year16 - 16

* Model 3 again but use birthyear and not year16
regress wage i.unemp_cat3 $rhs i.statefip i.birthyear, baselevels vce(cluster statefip)

******************
*** Question 20 **
******************
*(i)*
* (Model 1) 
regress wage i.unemp_cat3 $rhs, baselevels vce(cluster statefip)
*** significance test ***
test population10

* (Model 2) Add state fixed effects.
regress wage i.unemp_cat3 $rhs i.statefip, baselevels vce(cluster statefip)
*** significance test ***
test population10

* (Model 3) Add state and birth-year fixed effects.
regress wage i.unemp_cat3 $rhs i.statefip i.year16, baselevels vce(cluster statefip)
*** significance test ***
test population10


*** compare model 3 with and without state population ***
regress wage i.unemp_cat3 i.age i.race_cat6 female i.statefip i.year16 population10, baselevels vce(cluster statefip)
*** without ***
regress wage i.unemp_cat3 i.age i.race_cat6 female i.statefip i.year16, baselevels vce(cluster statefip)

*(ii)*
*Model 3 with categories
regress wage i.unemp_cat3 i.age i.race_cat6 female population10 i.statefip i.year16, baselevels vce(cluster statefip)
test 2.unemp_cat3 3.unemp_cat3

*Model 3 with a continuous variable
regress wage unemployment_rate i.age i.race_cat6 female population10 i.statefip i.year16, baselevels vce(cluster statefip)
test unemployment_rate