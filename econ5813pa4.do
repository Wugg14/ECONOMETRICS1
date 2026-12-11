*** econ5813pa4.do ***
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

******************
*** Question 2 ***
******************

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

******************
*** Question 3 ***
******************
*** Birth Quarter Dummy Variables ***
gen QOB1 = (birthqtr == 1)
gen QOB2 = (birthqtr == 2)
gen QOB3 = (birthqtr == 3)
gen QOB4 = (birthqtr == 4)

assert QOB1+QOB2+QOB3+QOB4==1

sum year
foreach yy of numlist `r(min)'/`r(max)' {
    gen year`yy' = (year==`yy')
    gen schoolyr`yy' = schoolyr*year`yy'
    label variable year`yy' "Year `yy'"
    label variable schoolyr`yy' "Year `yy' X schoolyr"
}

***********
*** III ***
***********
******************
*** Question 5 ***
******************
preserve
collapse (mean) schoolyr wage, by(year)

sum year
local firstyear = r(min)
local lastyear = r(max)

#delimit ;
twoway connected schoolyr year,
    lcolor(navy) lwidth(medthick) mcolor(navy) msize(small)
    title("Panel A: Average years of schooling, by year",
        size(medium) position(11) justification(left))
    xtitle("") xlabel(`firstyear'(2)`lastyear', labsize(small) angle(45))
    ytitle("Years of schooling", size(small))
    ylabel(, grid glcolor(gs14) glwidth(vthin) labsize(small))
    plotregion(lcolor(none))
    graphregion(color(white)) bgcolor(white)
    name(PanelA, replace) nodraw;

twoway connected wage year,
    lcolor(dkorange) lwidth(medthick) mcolor(dkorange) msize(small)
    title("Panel B: Average wage, by year",
        size(medium) position(11) justification(left))
    xtitle("Year", size(small))
    xlabel(`firstyear'(2)`lastyear', labsize(small) angle(45))
    ytitle("Average wage", size(small))
    ylabel(, grid glcolor(gs14) glwidth(vthin) labsize(small))
    plotregion(lcolor(none))
    graphregion(color(white)) bgcolor(white)
    name(PanelB, replace) nodraw;

graph combine PanelA PanelB,
    col(1) xsize(7) ysize(5) imargin(small)
    graphregion(color(white))
    note("Note: Means calculated across observations by year.", size(vsmall))
    name(Figure1, replace);

graph save Figure1 Econ5813PA4-Figure1.gph, replace;
#delimit cr;
restore

**********
*** IV ***
**********
******************
*** Question 6 ***
******************
* log wage var
gen ln_wage = ln(wage)

* 1. No state or year fixed effects (controls + age FEs only)
regress ln_wage schoolyr i.race_cat6 female i.age, robust

* 2. State fixed effects, no year fixed effects
regress ln_wage schoolyr i.race_cat6 female i.age i.statefip, vce(cluster statefip)

* 3. Both state and year fixed effects
regress ln_wage schoolyr i.race_cat6 female i.age i.statefip i.year, vce(cluster statefip)

xtset statefip
xtreg ln_wage schoolyr i.race_cat6 female i.age i.year, fe vce(cluster statefip)

******************
*** Question 7 ***
******************
* 2SLS by Hand, use QOB4 as reference, no controls
regress schoolyr QOB1 QOB2 QOB3, robust
* F Test
test QOB1 QOB2 QOB3
* sample code
predict double schoolyr_hat, xb
* Stage 2
regress ln_wage schoolyr_hat, robust

* 2SLS Stata function, use QOB4 as reference
ivregress 2sls ln_wage (schoolyr = QOB1 QOB2 QOB3), robust

* First stage regression with controls
regress schoolyr QOB1 QOB2 QOB3 i.race_cat6 female i.age i.statefip i.year, vce(cluster statefip)
* F Test
test QOB1 QOB2 QOB3

* 2SLS Stata function, include controls
ivregress 2sls ln_wage i.race_cat6 female i.age i.statefip i.year (schoolyr = QOB1 QOB2 QOB3), vce(cluster statefip)

* part B
* reduced form regression
regress ln_wage QOB1, robust
* local allows us to store vars for a session
local reducedFormVal = _b[QOB1]

* First stage
regress schoolyr QOB1, robust
local firstStageVal = _b[QOB1]

*IV
ivregress 2sls ln_wage (schoolyr = QOB1), robust
* Should match the schoolyr coefficient above
display "Reduced Form / First Stage = " `reducedFormVal' / `firstStageVal'
* Its a Match!

******************
*** Question 8 ***
******************
************************************************
*** Table #4 - Returns to schooling, by year ***
************************************************
global rhs "i.age i.race_cat6 female"

sum year
foreach yy of numlist `r(min)'/`r(max)' {
    di _newline(3) "Year: " `yy'
    eststo : regress ln_wage schoolyr $rhs i.statefip ///
        if year==`yy', robust
    estadd ysumm, mean
    estadd local Age_FE "Yes", replace
    estadd local State_FE "Yes", replace
    global ctitle = `"$ctitle"' + `""`yy'" "'
}

*******************************************;
*** Output Table #4 - Alternate version ***;
*******************************************;
#delimit ;
    esttab using econ5813PA4-Table4ALT.csv,
        replace label b(%9.4f) se(%9.4f) nogaps
        star(* .1 ** .05 *** .01)
        drop(25.age 1.race_cat6 *.age *.statefip)
        title("Table 4: Returns to schooling by year")
        mtitle($ctitle)
        stats(Age_FE State_FE ymean r2 N,
            label("Age fixed effects"
                "State fixed effects"
                "Mean of dependent variable"
                "R-squared"
                "Sample size") fmt(%9.4g));
#delimit cr;
eststo clear
macro drop ctitle

******************
*** Question 9 ***
******************
* Equation (2)

#delimit ;
regress ln_wage schoolyr schoolyr2011 schoolyr2012 schoolyr2013 
schoolyr2014 schoolyr2015 schoolyr2016 schoolyr2017 schoolyr2018 schoolyr2019 
schoolyr2020 schoolyr2021 schoolyr2022 schoolyr2023 schoolyr2024 i.race_cat6 
female i.age i.statefip i.year, vce(cluster statefip);

test schoolyr2011 schoolyr2012 schoolyr2013 schoolyr2014 schoolyr2015 
schoolyr2016 schoolyr2017 schoolyr2018 schoolyr2019 
schoolyr2020 schoolyr2021 schoolyr2022 schoolyr2023 schoolyr2024;

* Trying equation 3, should be total returns not variations from the 2010 baseline
regress ln_wage schoolyr2010 schoolyr2011 schoolyr2012 schoolyr2013 
schoolyr2014 schoolyr2015 schoolyr2016 schoolyr2017 schoolyr2018 schoolyr2019 
schoolyr2020 schoolyr2021 schoolyr2022 schoolyr2023 schoolyr2024 i.race_cat6 
female i.age i.statefip i.year, vce(cluster statefip);

#delimit cr;

