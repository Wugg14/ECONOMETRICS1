*** econ5813ps4.do ***
*** ------------------------------- ***
*** Created by Mark Steininger ***
***************************************
********************************************************
*** This program creates variables and estimates ***
*** regressions for ECON 5813 Project Assignment #2 ***
********************************************************
**************************
*** Begin the log file ***
**************************
capture log close
log using econ5813ps4_IPUMS_EXTRACT.log, replace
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


*****************
*** Question 9 ***
*****************
**need a female dummy var**
generate female = 0
replace female = 1 if sex == 2
label variable female "Female Dummy Variable"


** need a schoolyr variable to calculate exp**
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

*** calculate exp ***
gen float exp = 0
label variable exp "Portential Labor Market Expierence"
replace exp = age - schoolyr - 6
assert exp < age if !missing(exp)

*** add exp^2 variable ***
gen float exp_squared = exp^2
label variable exp "Portential Labor Market Expierence Squared"

*** Finally need the wage variable ***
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

*** now add interaction terms for sex ***
gen exp_female_interaction = exp*female
gen exp_squared_female_interaction = exp_squared*female

regress wage female exp exp_squared exp_female_interaction exp_squared_female_interaction

*************
*** Q8 a. ***
*************
test exp_female_interaction exp_squared_female_interaction
display invFtail(2, 76674, 0.05)    

*************
*** Q8 B. ***
*************
*** gonna need this variable from project 2 ***
gen byte married = 0
label variable married "Is This Individual Married"
replace married = inlist(marst, 1, 2)

gen married_female_interaction = married * female
regress wage married female married_female_interaction exp exp_squared schoolyr
display invttail(76673, 0.025)

*************
*** Q8 C. ***
*************
regress wage exp schoolyr
lincom exp - schoolyr

*************
*** Q8 D. ***
*************
gen married_age_interaction = married*age
regress wage schoolyr age married married_age_interaction if female == 0 

** rescale age **
gen age_scaled = age - 25
gen married_age_scaled_interaction = married*age_scaled

regress wage schoolyr age_scaled married married_age_scaled_interaction if female == 0 

*************
*** Q8 E. ***
*************
*** bring in education vars from project 2 ***
**all vals below HS diplomas**
gen byte elem = ((educd <= 61) | missing(educd))
** all vals with dimplomas or ged and some college**
gen byte hs = inrange(educd,63,71 )
** bachelors and associates**
gen byte college = (educd == 81 | educd == 101)
** masters and include other professional degrees**
gen byte ma = (educd == 114 | educd == 115)
gen byte phd = (educd == 116)

regress wage hs college ma phd exp
lincom college - hs - 10*exp