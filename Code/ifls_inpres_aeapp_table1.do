
clear all
cap log close
set more off
set matsize 11000

local user mafer // change this 
*DIRECTORIES 

cd "C:\Users\\`user'\Dropbox\INPRES\"

global path_out "AEA_P_P\data\"
global path_do "AEA_P_P\do\"
global path_log "AEA_P_P\log\"

** Read in data

/** 
Roster.dta file corresponds to main IFLS wave 1-5 and IFLS East data that contains socio-demographic characteristics 
pidlink is the person ID 

*/

use ${path_out}roster.dta, clear // Main IFLS wave 1-5 and IFLS East data


/*****************************************
Prep Data
*******************************************/

destring birth_provdist, replace force
*merge w/ birth place
merge m:1 birth_provdist using ${path_out}inpres_distcode, gen(mg_inpres) force // merge with Duflo school construction data. We replace to missing all the variables from her dataset.

*Primary school completion 

*start with edu level in any survey wave R (responded) reports edu level
gen completeprimary =  r_edu >= 3 & r_edu < 10 
*exactly primary school
replace completeprimary = 1 if r_edu == 2 & r_edu_grade == 7 
*excl. adult edu prim
*replace completeprimary = 1 if r_edu == 11 & r_edu_grade == 7 
*include islamic prim
replace completeprimary = 1 if r_edu == 72 & r_edu_grade == 7 
*excl. adult edu jr hi
*replace completeprimary = 1 if r_edu == 12
*include college
replace completeprimary = 1 if r_edu >= 60 & r_edu <= 63
*excl. adult edu hs or open uni
*replace completeprimary = 1 if r_edu == 13 | r_edu == 15
*include islamic jr hi or hs
replace completeprimary = 1 if r_edu == 73 | r_edu == 74
*exclude pesantren, other edu
replace completeprimary = . if r_edu == 10 | r_edu == 14 | r_edu > 74


*harmonize within pidl, take the max of the reported completed level
egen temp_maxcompleteprim = mode(completeprimary), max by(pidl)
replace completeprimary = temp_maxcompleteprim



*island indicator
gen birth_java = birth_prov == "31" | birth_prov == "32" /// 
	| birth_prov =="33" | birth_prov == "34" | birth_prov == "35" | birth_prov == "36"



*ethnicity
gen eth_miss = eth_java == . 
replace eth_java = 0 if eth_miss == 1 

* treatment variables 
gen young=1 if dob_y>=1963 & dob_y<1973
replace young=0 if dob_y>=1950 & dob_y<1963

gen youngXnin = young*nin

label var youngXnin "Born bet. 1963-1972 X INPRES"

*generate analyzed sample. Individuals are observed at multiple waves so need to tag one observation
gsort pidl wave dob_y dob_m -completeprim eth_java male
egen tag_dob_y = tag(pidl)
label var tag_dob_y "wave dob_y"


* Covariates 
global cov i.dob_y#c.ch71 i.dob_y#c.en71  i.dob_y#c.wsppc ///
	eth_java eth_miss i.dob_y i.dob_m 


*Table 1 Main result: complete primary 
*Panel A: expanded sample
gen sample_main = dob_y >= 1950 & dob_y <= 1972

eststo clear 
set more off
		areg completeprimary youngXnin  male ${cov} ///
			if tag_dob_y==1   & sample_main==1 , abs(birth_provdist) cluster(birth_provdist)
		sum completeprimary if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_completeprimary_main, title(4)
		
		areg completeprimary youngXnin  ${cov} ///
			if tag_dob_y==1 & male == 1  & sample_main==1 , abs(birth_provdist) cluster(birth_provdist)
		sum completeprimary if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_completeprimary1_main, title(4)
		
		areg completeprimary youngXnin  ${cov}  ///
			if tag_dob_y==1 & male == 0  & sample_main==1 , abs(birth_provdist) cluster(birth_provdist)
		sum completeprimary if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_completeprimary0_main, title(4)
		
	esttab 	r_completeprimary_main r_completeprimary1_main r_completeprimary0_main ///
				using "${path_log}table1_panelA_pandp.tex", ///
				cells(b(star label(Coef.) fmt(%9.3f)) se(par label(SE))) ///
				starlevels(* 0.10 ** 0.05 *** 0.01) legend label stats(N ymean r2, fmt(0 3 2) ///
				label("No. of obs." "Dep. var. mean" "R-squared")) ///
				mtitles("All-" "Male" "Female" ) collabels(none) numbers ///
				keep(youngXnin) varwidth(30) modelwidth(8) replace
	

*Panel B: restricted sample
*restricted sample 

cap drop sample_rest
gen sample_rest = (dob_y >= 1957 & dob_y <= 1962) | (dob_y >=1968 & dob_y <= 1972)
eststo clear 
set more off
		areg completeprimary youngXnin  male ${cov} ///
			if tag_dob_y==1   & sample_rest==1 , abs(birth_provdist) cluster(birth_provdist)
		sum completeprimary if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_completeprimary_rest, title(4)
		
		areg completeprimary youngXnin  ${cov} ///
			if tag_dob_y==1 & male == 1  & sample_rest==1 , abs(birth_provdist) cluster(birth_provdist)
		sum completeprimary if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_completeprimary1_rest, title(4)
		
		areg completeprimary youngXnin  ${cov}  ///
			if tag_dob_y==1 & male == 0  & sample_rest==1 , abs(birth_provdist) cluster(birth_provdist)
		sum completeprimary if e(sample)	
		estadd	scalar ymean = r(mean)	
		eststo 	r_completeprimary0_rest, title(4)
		
	esttab 	r_completeprimary_rest r_completeprimary1_rest r_completeprimary0_rest ///
				using "${path_log}table1_panelB_pandp.tex", ///
				cells(b(star label(Coef.) fmt(%9.3f)) se(par label(SE))) ///
				starlevels(* 0.10 ** 0.05 *** 0.01) legend label stats(N ymean r2, fmt(0 3 2) ///
				label("No. of obs." "Dep. var. mean" "R-squared")) ///
				mtitles("All-" "Male" "Female" ) collabels(none) numbers ///
				keep(youngXnin) varwidth(30) modelwidth(8) replace

		
