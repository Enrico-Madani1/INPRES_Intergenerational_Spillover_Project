

The main IFLS wave 1-5 data can be requested at: https://www.rand.org/well-being/social-and-behavioral-policy/data/FLS/IFLS/access.html
The IFLS East data can be requested at: https://surveymeter.org/research/3/iflseast

INPRES school construction data was generously provided by Ester Duflo. Please contact her for access to this data, which contains the number of schools contructed during the INPRES program at the district level and other district's characteristics. We merge it at the district of birth level.


Programs in the Code folder

1) The dofile ifls_inpres_aeapandp_table1.do creates Table 1 using the compilation of wave 1 through 5 from the main IFLS and IFLS-East 2012 data. This data correspond to roster.dta in the data folder. 
The data file Inpres-discode.dta also used in this do-file correspond to Duflo's school construction data and the crosswalk.

2) The dofile  ifls_inpres_aea_table2.do creates Table 2. This do file requires children.dta and edu.dta located in the data folder. 
The data file children.dta was created using the main IFLS and IFLS-E, identifying children born to the first generation using the roster household relationship across waves, and merged with Duflo's INPRES data to get the mother's and father's district of birth. 
The variable pidlink identifies the child, mom_pidlink identifies the child's mother, dad_pidlink identifies the child's father based on the relationships in the roster.

The data file edu.dta was created using the education module from the main IFLS and IFLS-E. These data contains the primary test scores. 
 