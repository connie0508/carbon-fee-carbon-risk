/*=====================================================================
  Figures 1-3 of the report
  Stata 12 or later. Run AFTER did_analysis.do and stress_test.do:
      do did_analysis.do
      do stress_test.do
      do make_figures.do
  Input : coef_main.dta  (from did_analysis.do: event-study and
                          heterogeneity coefficients, number of firms)
          curve.dta      (from stress_test.do: exposure by fee rate)
  Output: fig1_event.png   Figure 1  event study, 95% CI
          fig2_esg.png     Figure 2  ESG disparity groups, 95% CI
          fig3_curve.png   Figure 3  loans to new high-risk firms
  Confidence intervals use t(G - 1), G = number of firm clusters,
  the same critical value as xtreg, vce(cluster).
  ASCII only, so the file opens in any Stata version.
=====================================================================*/

version 12
clear all
set more off

foreach f in coef_main.dta curve.dta {
    capture confirm file "`f'"
    if _rc {
        display as error "Cannot find `f' in `c(pwd)'"
        display as error "Run did_analysis.do and stress_test.do first."
        exit 601
    }
}

* colours (RGB)
local navy   "31 78 121"
local light  "143 168 191"
local red    "192 57 43"
local maroon "142 44 60"
local blue   "37 125 224"
local orange "244 114 48"

*======================================================================
* Figure 1: event study (main sample, base year 2023)
*======================================================================
use "coef_main.dta", clear
capture confirm variable n
if _rc {
    display as error "coef_main.dta has no firm count: re-run did_analysis.do first."
    exit 111
}
keep if substr(term, 1, 1) == "t"
gen year = real(substr(term, 2, 4))
quietly summarize n
local G  = r(max)
local tc = invttail(`G' - 1, 0.025)
set obs `=_N + 1'
replace year = 2023 in l
replace b    = 0    in l
replace se   = 0    in l
sort year
gen double lo = b - `tc' * se
gen double hi = b + `tc' * se
gen str10 lab = cond(b > 0, "+", "") + string(b, "%5.3f")
replace lab = "Base year" if year == 2023
gen lpos = 3
replace lpos = 4 if year == 2021

twoway (line b year, lcolor("`light'") lwidth(medthin)) ///
       (rcap lo hi year if year != 2023, lcolor("`navy'") lwidth(medthick) msize(medlarge)) ///
       (scatter b year, msymbol(O) mcolor("`navy'") msize(medium) ///
            mlabel(lab) mlabvposition(lpos) mlabcolor(gs4) mlabsize(small) mlabgap(small)), ///
    yline(0, lcolor(gs10) lwidth(thin)) ///
    xline(2023.5, lpattern(dash) lcolor("`red'")) ///
    text(0.255 2023.57 "After fee rate" "announcement", placement(se) color("`red'") size(small)) ///
    xlabel(2019(1)2025, labsize(small) nogrid) xscale(range(2018.7 2025.6)) ///
    ylabel(-0.2(0.1)0.2, angle(horizontal) format(%4.1f) labsize(small) nogrid) ///
    yscale(range(-0.27 0.27)) ///
    xtitle("") ///
    ytitle("TCRI difference relative to 2023 (rating notches)", size(small)) ///
    legend(off) graphregion(color(white)) plotregion(color(white) lcolor(white)) ///
    xsize(7) ysize(4)
graph export "fig1_event.png", replace width(2000)

*======================================================================
* Figure 2: high vs low ESG disparity (main sample)
*======================================================================
use "coef_main.dta", clear
keep if inlist(term, "high", "low", "diff")
quietly summarize n if term == "diff"
local G  = r(mean)
local tc = invttail(`G' - 1, 0.025)
quietly summarize b if term == "diff"
local db = r(mean)
quietly summarize se if term == "diff"
local ds = r(mean)
local pdiff = string(2 * ttail(`G' - 1, abs(`db' / `ds')), "%5.3f")
quietly summarize n if term == "high"
local nh = r(mean)
quietly summarize n if term == "low"
local nl = r(mean)
drop if term == "diff"
gen y = (term == "high")
gen double lo = b - `tc' * se
gen double hi = b + `tc' * se
gen str10 lab = string(b, "%5.3f")

twoway (rcap lo hi y if y == 1, horizontal lcolor("`navy'") lwidth(medthick) msize(medlarge)) ///
       (rcap lo hi y if y == 0, horizontal lcolor("`maroon'") lwidth(medthick) msize(medlarge)) ///
       (scatter y b if y == 1, msymbol(D) mcolor("`navy'") msize(medlarge) ///
            mlabel(lab) mlabposition(12) mlabcolor(gs4) mlabsize(small) mlabgap(medium)) ///
       (scatter y b if y == 0, msymbol(D) mcolor("`maroon'") msize(medlarge) ///
            mlabel(lab) mlabposition(12) mlabcolor(gs4) mlabsize(small) mlabgap(medium)), ///
    xline(0, lpattern(dash) lcolor("`red'")) ///
    ylabel(1 `""High disparity" "(`nh' firms)""' 0 `""Low disparity" "(`nl' firms)""', ///
        angle(horizontal) labsize(small) noticks nogrid) ///
    yscale(range(-0.6 1.6)) ///
    xlabel(-0.4(0.1)0.1, format(%4.1f) labsize(small) nogrid) ///
    xtitle("Post-policy change in TCRI (negative = relative improvement)", size(small) margin(0 0 0 3)) ///
    ytitle("") ///
    note("95% confidence intervals; difference between groups p = `pdiff'", size(small) margin(0 0 0 2)) ///
    legend(off) graphregion(color(white)) plotregion(color(white) lcolor(white)) ///
    xsize(6.4) ysize(4.6)
graph export "fig2_esg.png", replace width(2000)

*======================================================================
* Figure 3: loans to new high-risk firms by fee rate (stacked)
*======================================================================
use "curve.dta", clear
sort fee
quietly summarize nfirm if fee == 1500
local n15 = r(mean)
quietly summarize loan_all if fee == 1500
local v15  = r(mean)
local v15t = string(`v15', "%6.1f")
gen double tot = loan_pub + loan_pri
* step shape: each value holds until the next 5-NTD grid point
gen long seq = _n
expand 2
bysort seq: gen byte k = _n
replace fee = fee + 5 if k == 2
drop if fee > 3000
sort seq k

twoway (area tot fee, color("`orange'") lcolor("`orange'") lwidth(vthin)) ///
       (area loan_pub fee, color("`blue'") lcolor("`blue'") lwidth(vthin)) ///
       (line loan_pub fee, lcolor(white) lwidth(medthick)) ///
       (pci 415 1050 `v15' 1500, lcolor(gs8) lwidth(thin)), ///
    xline(100 300 1500, lpattern(shortdash) lcolor(gs8) lwidth(thin)) ///
    text(1070 100 "100", placement(e) color(gs6) size(small)) ///
    text(1070 300 "300", placement(e) color(gs6) size(small)) ///
    text(1070 1500 "1,500", placement(e) color(gs6) size(small)) ///
    text(430 1050 "At 1,500 NTD: `n15' firms, `v15t'", placement(w) color(gs3) size(small)) ///
    xlabel(0(500)3000, format(%9.0fc) labsize(small) noticks) xscale(range(0 3000)) ///
    ylabel(0(200)1000, angle(horizontal) format(%9.0fc) labsize(small) noticks ///
        grid glcolor(gs14) glwidth(thin)) ///
    yscale(range(0 1100) noline) ///
    xtitle("Carbon fee rate (NTD per tonne CO2e)", size(small) margin(0 0 0 3)) ///
    ytitle("Loans to new high-risk firms (100 million NTD)", size(small)) ///
    legend(order(2 "Eight public banks" 1 "Private banks") rows(1) ///
        position(11) ring(1) size(small) region(lcolor(white))) ///
    graphregion(color(white)) plotregion(color(white) lcolor(white)) ///
    xsize(7.2) ysize(4)
graph export "fig3_curve.png", replace width(2000)

display _n "Figures saved: fig1_event.png  fig2_esg.png  fig3_curve.png"
