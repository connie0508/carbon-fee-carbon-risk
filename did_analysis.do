/*=====================================================================
  Carbon fee DiD analysis  (Table 3, Figure 1, Figure 2)
  Stata 12 or later. No user-written packages needed (no reghdfe/ssc).

  Input : A_panel_1217v4.dta       (2019-2025 balanced panel, main sample)
          A_panel_2225_1217v4.dta  (2022-2025 balanced panel, robustness)
          (v4 = emission scope re-checked + sustainability-report verification)
  Output: did_results.log   (all regression output)
          coef_main.dta/.csv, coef_robust.dta/.csv  (coefficients and
          number of firms; make_figures.do draws Figures 1-2 from them)

  Model : TCRI_it = b*(Treat x Post) + controls(t-1) + firm FE
                    + industry x year FE,  SE clustered by firm
  Sample: drops 3 firms not covered by the carbon fee
          (4904 telecom, 8341 waste treatment, 8473 water)
  ASCII only, so the file opens in any Stata version.
=====================================================================*/

version 12
clear all
set more off
capture set matsize 800
capture log close

* Working directory: run this file from the package folder, e.g.
*     cd "C:\carbon_fee"
*     do did_analysis.do
* Use a folder path with English letters only (older Stata versions
* cannot read Chinese characters in a path).
foreach f in A_panel_1217v4.dta A_panel_2225_1217v4.dta {
    capture confirm file "`f'"
    if _rc {
        display as error "Cannot find `f' in the current folder: `c(pwd)'"
        display as error "Files with .dta in this folder (check the exact file names):"
        dir *.dta
        display as error "The TEJ data files are not included in the public package (TEJ license);"
        display as error "see README, section on data access."
        display as error "Rename the file to `f' or cd to the right folder, then run again."
        exit 601
    }
}

log using "did_results.log", text replace

*----------------------------------------------------------------------
* prep: load a panel, drop non-fee firms, build ESG disparity groups
*----------------------------------------------------------------------
capture program drop prep
program define prep
    args file
    use "`file'", clear

    * 1) drop firms not covered by the carbon fee
    drop if inlist(code, "4904", "8341", "8473")

    * 2) ESG disparity: coefficient of variation of 2022 E, S, G scores
    *    (computed BEFORE dropping rows with missing controls)
    egen double esg_sd = rowsd(esg_e esg_s esg_g)
    egen double esg_mn = rowmean(esg_e esg_s esg_g)
    gen  double cv     = esg_sd / esg_mn
    bysort code: egen double cv22 = max(cond(year == 2022, cv, .))
    quietly summarize cv22 if year == 2022, detail
    gen high = (cv22 > r(p50)) if !missing(cv22)
    display "CV median (2022) = " r(p50)

    * 2b) pre-policy (2022) firm size, for the size x year robustness column
    bysort code: egen double s22 = max(cond(year == 2022, size, .))

    * 3) estimation sample: rows with TCRI and all lagged controls
    keep if !missing(tcri, l_size, l_lev, l_roa)

    * 4) panel id and industry x year groups
    egen fid     = group(code)
    egen indyear = group(ind year)
    xtset fid year

    * 5) interaction terms for the heterogeneity test (fully interacted:
    *    controls and industry x year FE are also interacted with high)
    gen post_high = post * high
    gen tp_high   = treatpost * high
    foreach v in l_size l_lev l_roa {
        gen `v'_h = `v' * high
    }
    egen iyh = group(indyear high)


    * 6) firms whose 2022 Taiwan emission had to be inferred from another
    *    year, or only a global total is disclosed (reported value >= 25,000 t)
    gen judge = 0
    foreach c in 1402 1504 1532 2104 2303 2308 2317 2324 2387 2392 2409 2457 2472 2492 3017 3231 4438 5388 6274 6285 9904 {
        replace judge = 1 if code == "`c'"
    }
end

*----------------------------------------------------------------------
* runall: Table 3, event study, heterogeneity for one sample
*----------------------------------------------------------------------
capture program drop runall
program define runall
    args file tag
    prep "`file'"
    local X l_size l_lev l_roa

    display _n "==================== SAMPLE: `tag' ===================="
    tab treat if year == 2022

    *--- Table 3 -------------------------------------------------------
    quietly xtreg tcri treatpost i.indyear, fe vce(cluster fid)
    estimates store c1
    quietly xtreg tcri treatpost `X' i.indyear, fe vce(cluster fid)
    estimates store c2
    quietly xtreg tcri treatpost2023 `X' i.indyear, fe vce(cluster fid)
    estimates store c3
    quietly xtreg tcri treatpost `X' i.indyear if judge == 0, fe vce(cluster fid)
    estimates store c4
    quietly xtreg tcri treatpost `X' c.s22#i.year i.indyear, fe vce(cluster fid)
    estimates store c5
    display _n "--- TABLE 3 (`tag'):  (1) no controls  (2) main  (3) post=2023  (4) drop firms with inferred 2022 emission  (5) + 2022 size x year"
    estimates table c1 c2 c3 c4 c5, keep(treatpost treatpost2023 `X') ///
        b(%9.3f) se(%9.3f) p(%9.3f) stats(N N_g)

    *--- Event study (base year 2023) ----------------------------------
    quietly levelsof year, local(yrs)
    local ev ""
    local pre ""
    foreach y of local yrs {
        if `y' != 2023 {
            gen t`y' = treat * (year == `y')
            local ev  `ev' t`y'
            if `y' < 2023 local pre `pre' t`y'
        }
    }
    quietly xtreg tcri `ev' `X' i.indyear, fe vce(cluster fid)
    estimates store es
    display _n "--- EVENT STUDY (`tag'), base year 2023"
    estimates table es, keep(`ev') b(%9.3f) se(%9.3f) p(%9.3f) stats(N N_g)
    display _n "--- Joint pre-trend test (`tag'): `pre'"
    test `pre'

    * save event-study coefficients for Figure 1
    tempname h
    postfile `h' str12 term double b se n using "coef_`tag'.dta", replace
    foreach v of local ev {
        post `h' ("`v'") (_b[`v']) (_se[`v']) (e(N_g))
    }

    *--- Heterogeneity: ESG disparity ----------------------------------
    quietly xtreg tcri treatpost `X' i.indyear if high == 1, fe vce(cluster fid)
    estimates store hi
    post `h' ("high") (_b[treatpost]) (_se[treatpost]) (e(N_g))
    quietly xtreg tcri treatpost `X' i.indyear if high == 0, fe vce(cluster fid)
    estimates store lo
    post `h' ("low") (_b[treatpost]) (_se[treatpost]) (e(N_g))
    quietly xtreg tcri treatpost tp_high `X' l_size_h l_lev_h l_roa_h i.iyh, fe vce(cluster fid)
    estimates store df
    post `h' ("diff") (_b[tp_high]) (_se[tp_high]) (e(N_g))
    postclose `h'
    display _n "--- HETEROGENEITY (`tag'): high disparity / low disparity / difference (tp_high)"
    estimates table hi lo, keep(treatpost) b(%9.3f) se(%9.3f) p(%9.3f) stats(N N_g)
    estimates table df, keep(treatpost tp_high) b(%9.3f) se(%9.3f) p(%9.3f)

    * export coefficients to csv
    preserve
    use "coef_`tag'.dta", clear
    outsheet using "coef_`tag'.csv", comma replace
    restore
end

runall "A_panel_1217v4.dta"      main
runall "A_panel_2225_1217v4.dta" robust

log close
