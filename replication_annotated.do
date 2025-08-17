clear

*import data*
cd "D:/File_Location_Here"
use Data_File_Name_Here.dta

*generate variables:*

/*Employment was calculated using the number of "full-time-equivalent" employees at each 
restaraunt. Part-time employees were weighted as half of a full-time employee*/

gen FTE1 = empft + nmgrs + 0.5 * emppt
gen FTE2 = empft2 + nmgrs2 + 0.5 * emppt2

/*generate binary variables indicating whether restaurant's starting wage = the previous minimum wage in for both February (pre) (minst) and November (post) (minst2)*/
gen minst = 0
replace minst = 1 if wage_st == 4.25
gen minst2 = 0
replace minst2 = 1 if wage_st2 == 4.25

*/generate dummies indicating whether restaruant's starting wage = NJ's new minimum wage for both February and November*/

gen minst5 = 0
replace minst5 = 1 if wage_st <= 5.051 & wage_st >= 5.049
gen minst52 = 0
replace minst52 = 1 if wage_st2 <= 5.051 & wage_st2 >= 5.049

*generate variables measuring the price of meals before and after the change*

gen pmeal = psoda + pfry + pentree
gen pmeal2 = psoda2 + pfry2 + pentree2

*variables measuring the absolute and % change in FTE employees*

gen dFTE = FTE1 - FTE2
gen dpctFTE = dFTE/FTE1


*Robustness/Specifecation check variables:*
*alternative weightings for FTE employees to check that results remain similar*
gen r1FTE1 = empft + nmgrs + 0.4 * emppt
gen r1FTE2 = empft2 + nmgrs2 + 0.4 * emppt2
gen r2FTE1 = empft + nmgrs + 0.6 * emppt
gen r2FTE2 = empft2 + nmgrs2 + 0.6 * emppt2
gen r1dFTE = r1FTE1 - r1FTE2
gen r2dFTE = r2FTE1 - r2FTE2

*Variable indicating whether a NJ restaurant is low wage or high wage*

gen highlow = 0 if state == 1 & wage_st == 4.25
replace highlow = 1 if state == 1 & wage_st >= 5

*One hot encoded dummy indicating the franchise*

gen BK = 0
replace BK = 1 if chain == 1
gen KFC = 0
replace KFC = 1 if chain == 2
gen ROY = 0
replace ROY = 1 if chain == 3
gen wendys = 0
replace wendys = 1 if chain == 4

*----------------------------------------------------------------------*

*ttests for differneces in means between states after the increase*
*ttests for differences in means between states before increase*
*Table 1 in paper*

asdoc ttest wage_st, by(state) replace 
asdoc ttest wage_st2, by(state) rowappend
asdoc ttest FTE1, by(state) rowappend 
asdoc ttest FTE2, by(state) rowappend
asdoc ttest minst, by(state) rowappend
asdoc ttest minst2, by(state) rowappend
asdoc ttest pmeal, by(state) rowappend
asdoc ttest pmeal2, by(state) rowappend 
asdoc ttest hrsopen, by(state) rowappend
asdoc ttest hrsopen2, by(state) rowappend

*Histogram of the distribution of starting wages for Nov vs Feb in NJ*
*Graph 1 in paper*

twoway (histogram wage_st2 if state==1, start(4.25) width(.25) color(green)) (histogram wage_st if state==1, start(4.25) width(.25) fcolor(none) lcolor(black)), legend(order(1 "February" 2 "November"))

*Histogram of the distribution of starting wages for Nov vs Feb in PA*
*Graph 2 in paper*

twoway (histogram wage_st2 if state==0, start(4.25) width(.25) color(green)) (histogram wage_st if state==0, start(4.25) width(.25) fcolor(none) lcolor(black)), legend(order(1 "February" 2 "November"))

*ttests for differences within PA*
preserve
drop if centralj == 1
drop if southj == 1
drop if northj == 1
ttest wage_st == wage_st2
ttest FTE1 == FTE2
ttest minst == minst2
ttest pmeal == pmeal2
ttest hrsopen == hrsopen2
restore

*ttests for differences within NJ*
preserve
drop if pa1 == 1
drop if pa2 == 1
ttest wage_st == wage_st2
ttest FTE1 == FTE2
ttest minst == minst2
ttest pmeal == pmeal2
ttest hrsopen == hrsopen2
restore

*Difference in Differences*
*Table 2 in paper*

asdoc ttest FTE1, by(state) replace
asdoc ttest FTE2, by(state) rowappend
asdoc ttest dFTE, by(state) rowappend
asdoc ttest dpctFTE, by(state) rowappend
 
*differences for NJ establishments paying minimum wage before change versus those offering above minimum wage*

preserve
drop if state == 0
asdoc ttest FTE1, by(minst) replace
asdoc ttest FTE2, by(minst) rowappend
asdoc ttest dFTE, by(minst) rowappend
asdoc ttest dpctFTE, by(minst) rowappend

*difference in means by low and high wage restaraunts in NJ*
asdoc ttest FTE1, by(highlow) replace
asdoc ttest FTE2, by(highlow) rowappend
asdoc ttest dFTE, by(highlow) rowappend
restore 

*PART 3*
*Reduced Form Models*
asdoc reg dFTE state, replace nest
asdoc reg dFTE state chain co_owned, nest

gen gap = 5.05 - wage_st if wage_st <= 5.05
replace gap = 0 if state == 0
asdoc reg dFTE gap, replace nest
asdoc reg dFTE gap chain co_owned, nest
asdoc reg dFTE gap chain co_owned northj southj centralj, nest

*PART 4*
/*models with the gap between NJ previous wages below the new minimum as the independent variable*/

*NJ's effect part time = 0.5*
asdoc reg dFTE state BK KFC ROY co_owned, replace nest
*NJ's effect part time = 0.4*
asdoc reg r1dFTE state BK KFC ROY co_owned, nest
*NJ's effect part time = 0.6*
asdoc reg r2dFTE state BK KFC ROY co_owned, nest
*NJ's effect with region*
asdoc reg dFTE state BK KFC ROY shore, nest


*gap's effect part time = 0.5*
asdoc reg dFTE gap BK KFC ROY co_owned, nest
*gap's effect part time = 0.4*
asdoc reg r1dFTE gap BK KFC ROY co_owned, nest
*gap's effect part time = 0.6*
asdoc reg r2dFTE gap BK KFC ROY co_owned, nest
*gap's effect with region*
asdoc reg dFTE gap BK KFC ROY co_owned shore, nest



