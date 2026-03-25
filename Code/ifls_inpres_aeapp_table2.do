
clear all
cap log close
set more off
set matsize 11000

local user mtriy // change this 
*DIRECTORIES 

cd "C:\Users\\`user'\Dropbox\INPRES\"

global path_out "AEA_P_P\data\"
global path_do "AEA_P_P\do\"
global path_log "AEA_P_P\log\"

/** Read in data
This file has 
Main IFLS wave 1-5 and IFLS East data merged with Duflo's data
This file has the mother-child, father-child pairs
pidlink is the child's ID, mom_`var' is the mother's char, dad_`var' is the father's char

We replace to missing variables from Duflo's dataset
*/
use ${path_pnp}children, clear

foreach var in mom dad{
	cap drop `var'_young 
	cap drop `var'_youngXnin

	gen `var'_young=1 if `var'_yob >=1963 & `var'_yob <1973
	replace `var'_young=0 if `var'_yob >=1950 & `var'_yob <1963


	gen `var'_youngXnin=`var'_young*`var'_nin
	
}

replace dad_mob=int(dad_mob) // 1 change
replace mom_mob=int(mom_mob) // 2 changes

* Merging edu variables: test score in elementary school 

merge m:1 pidl using ${path_pnp}edu, gen(mg_edu)


egen tempjava = max(eth_java), by(pidl)
replace eth_java = tempjava
cap drop temp*


gen eth_miss = eth_java == . 
replace eth_java = 0 if eth_miss == 1 


cap drop ch_first 
gen ch_first=ch_birth_order==1 if ch_birth_order!=.

cap drop temp
egen temp = min(dob_y), by(mom_pidl)
replace ch_first = 1 if temp == dob_y & ch_first == . 
replace ch_first = 0 if temp != dob_y & ch_first == . & dob_y < .
drop temp

gen wave_east=cond(wave==6,1,0)


* Get one primary school test score per person
cap drop tag*



gsort pidl z_totprim prim_examyr mom_birthprovdis mom_yob mom_mob dob_y dob_m 
egen tag=tag(pidl)


global covmom i.mom_yob#c.mom_ch71 i.mom_yob#c.mom_en71  mom_yob#c.mom_wsppc  i.mom_yob  i.mom_mob i.dob_m i.dob_y eth_java eth_miss ch_first male 
global covdad i.dad_yob#c.dad_ch71 i.dad_yob#c.dad_en71  dad_yob#c.dad_wsppc  i.dad_yob  i.dad_mob i.dob_m i.dob_y eth_java eth_miss ch_first male  


****** Intergen regressions- analyze mom and dad separately
label var mom_youngXnin "Mother born between 1962-1972 X Inpres"
label var dad_youngXnin "Father born between 1962-1972 X Inpres"

*** Table 2
eststo clear 

*mom exposure
areg z_totprim mom_youngXnin ${covmom} i.prim_examyr    if  tag==1 & mom_yob>= 1950 & mom_yob <= 1972 & prim_examyr>1986 & prim_examyr <2015, abs(mom_birthprovdis) cluster(mom_birthprovdis)
		sum z_totprim if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_z_totprim_mom, title(4)

*boys vs girls
foreach i in 1 0 {
	areg z_totprim mom_youngXnin ${covmom} i.prim_examyr    if tag==1 & mom_yob>= 1950 & mom_yob <= 1972 & prim_examyr>1986 & prim_examyr <2015 & male==`i', abs(mom_birthprovdis) cluster(mom_birthprovdis)
		sum z_totprim if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_z_totprim_mom`i', title(4)	
}
*dad exposure
areg z_totprim dad_youngXnin ${covdad} i.prim_examyr   if tag==1 & dad_yob>= 1950 & dad_yob <= 1972 & prim_examyr>1986 & prim_examyr <2015, abs(dad_birthprovdis) cluster(dad_birthprovdis)
		sum z_totprim if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_z_totprim_dad, title(4)
*boys vs girls
foreach i in 1 0 {
	areg z_totprim mom_youngXnin ${covmom} i.prim_examyr    if tag==1 & mom_yob>= 1950 & mom_yob <= 1972 & prim_examyr>1986 & prim_examyr <2015 & male==1, abs(mom_birthprovdis) cluster(mom_birthprovdis)
		sum z_totprim if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_z_totprim_dad`i', title(4)
}

	esttab 	r_z_totprim_mom r_z_totprim_mom1 r_z_totprim_mom0 ///
			r_z_totprim_dad r_z_totprim_dad1 r_z_totprim_dad0 ///
				using "${path_log}table2_panelA.tex", ///
				cells(b(star label(Coef.) fmt(%9.3f)) se(par label(SE))) ///
				starlevels(* 0.10 ** 0.05 *** 0.01) legend label stats(N r2, fmt(0 3 2) ///
				label("No. of obs." "Dep. var. mean" "R-squared")) ///
				mtitles("All-" "Boys" "Girls" "All-" "Boys" "Girls" ) collabels(none) numbers ///
				keep(mom_youngXnin dad_youngXnin) varwidth(30) modelwidth(8) replace
				

* Panel B: Restricted sample
label var mom_youngXnin "Mother born between 1968-1972 X Inpres"
label var dad_youngXnin "Father born between 1968-1972 X Inpres"

eststo clear 

*mom exposure
areg z_totprim mom_youngXnin ${covmom} i.prim_examyr  if tag==1 &  ( (mom_yob>= 1957  & mom_yob <= 1962) | (mom_yob>= 1968  & mom_yob <= 1972)) & prim_examyr>1986 & prim_examyr <2015, abs(mom_birthprovdis) cluster(mom_birthprovdis)
		sum z_totprim if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_z_totprim_mom, title(4)
*boys vs girls
foreach i in 1 0 {
	areg z_totprim mom_youngXnin ${covmom} i.prim_examyr  if tag==1 & male==`i' &  ( (mom_yob>= 1957  & mom_yob <= 1962) | (mom_yob>= 1968  & mom_yob <= 1972)) & prim_examyr>1986 & prim_examyr <2015, abs(mom_birthprovdis) cluster(mom_birthprovdis)
		sum z_totprim if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_z_totprim_mom`i', title(4)
}		
*dad exposure
areg z_totprim dad_youngXnin ${covdad} i.prim_examyr  if tag==1 &  ( (dad_yob>= 1957  & dad_yob <= 1962) | (dad_yob>= 1968  & dad_yob <= 1972)) & prim_examyr>1986 & prim_examyr <2015, abs(dad_birthprovdis) cluster(dad_birthprovdis)
		sum z_totprim if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_z_totprim_dad, title(4)
*boys vs girls
foreach i in 1 0 {
	areg z_totprim dad_youngXnin ${covdad} i.prim_examyr  if tag==1 &  ( (dad_yob>= 1957  & dad_yob <= 1962) | (dad_yob>= 1968  & dad_yob <= 1972)) & prim_examyr>1986 & prim_examyr <2015 & male==`i', abs(dad_birthprovdis) cluster(dad_birthprovdis)
		sum z_totprim if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_z_totprim_dad`i', title(4)
}
		
	esttab 	r_z_totprim_mom r_z_totprim_mom1 r_z_totprim_mom0 ///
			r_z_totprim_dad r_z_totprim_dad1 r_z_totprim_dad0 ///
				using "${path_log}table2_panelB.tex", ///
				cells(b(star label(Coef.) fmt(%9.3f)) se(par label(SE))) ///
				starlevels(* 0.10 ** 0.05 *** 0.01) legend label stats(N r2, fmt(0 3 2) ///
				label("No. of obs." "Dep. var. mean" "R-squared")) ///
				mtitles("All-" "Boys" "Girls" "All-" "Boys" "Girls" ) collabels(none) numbers ///
				keep(mom_youngXnin dad_youngXnin) varwidth(30) modelwidth(8) replace

