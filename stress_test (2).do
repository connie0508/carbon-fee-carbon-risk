/*=====================================================================
  Carbon fee stress test on bank loans  (Table 4, Figure 3)
  Stata 12 or later. No user-written packages needed.

  Input : A_panel_2225_1217v4.dta  (firm panel: emissions, EBIT, ICR 2025)
          bank_loans.dta  (extract: bank ym fid loan tejind), or
          bank_loans.xlsx (TEJ bank loan detail, 2018/12-2025/12,
                           original column order, header in row 1)
  Output: stress_results.log   Table 4, bank-group exposure, curve
          stress_firms.csv     fee payers, carbon cost, break-even rate
          curve.dta / curve.csv  exposure by fee rate (step 5 NTD),
                               used by make_figures.do for Figure 3

  Rules : fee payer  = latest Taiwan scope 1+2 emission >= 25,000 t
                       and industry covered by the fee
          carbon cost= (E - 25,000) x rate / 1000   (thousand NTD)
                       preferential 100 NTD & high-leakage: E x 0.2 x rate
          interest   = EBIT / ICR (2025)
          existing high risk = EBIT <= 0 or ICR < 1
          new high risk      = (EBIT - cost) / interest < 1
          break-even rate p* = (EBIT - interest) x 1000 / (E - 25,000)
          loss upper bound   = loans x LGD (45%; 25% and 60% sensitivity)
  ASCII only, so the file opens in any Stata version.
=====================================================================*/

version 12
clear all
set more off
capture log close

* Working directory: run this file from the package folder, e.g.
*     cd "C:\carbon_fee"
*     do stress_test.do
* Use a folder path with English letters only (older Stata versions
* cannot read Chinese characters in a path).
capture confirm file "A_panel_2225_1217v4.dta"
if _rc {
    display as error "Cannot find A_panel_2225_1217v4.dta in the current folder: `c(pwd)'"
    display as error "Files with .dta in this folder (check the exact file names):"
    dir *.dta
    display as error "The TEJ data files are not included in the public package (TEJ license);"
    display as error "see README, section on data access."
    exit 601
}
* bank loan data: bank_loans.dta (5-column extract, preferred) or the
* original TEJ export bank_loans.xlsx
capture confirm file "bank_loans.dta"
local loandta = (_rc == 0)
if `loandta' == 0 {
    capture confirm file "bank_loans.xlsx"
    if _rc {
        display as error "Cannot find bank_loans.dta or bank_loans.xlsx in: `c(pwd)'"
        dir *.dta
        dir *.xlsx
        exit 601
    }
}

log using "stress_results.log", text replace

global K   25000
global LGD 0.45

*======================================================================
* 1. Bank loans: 34 domestic banks, 2025/12
*======================================================================
if `loandta' == 1 {
    * extract of the TEJ export: bank ym fid loan tejind
    use bank ym fid loan tejind using "bank_loans.dta", clear
}
else {
    import excel using "bank_loans.xlsx", cellrange(A2) clear
    * columns by position: A = bank code, C = year-month, E = firm code,
    *                      H = loan amount (thousand NTD), AB = TEJ industry
    keep A C E H AB
    rename A  bank
    rename C  ym
    rename E  fid
    rename H  loan
    rename AB tejind
}
capture confirm string variable fid
if _rc tostring fid, replace
capture confirm numeric variable bank
if _rc destring bank, replace
capture confirm numeric variable loan
if _rc destring loan, replace
replace fid = trim(fid)
gen tejc = word(tejind, 1)
quietly count
display "loan records read = " r(N)

* TEJ industry code of each firm = value in its latest year-month
preserve
    drop if tejc == ""
    sort fid ym
    by fid: keep if _n == _N
    keep fid tejc
    save "tmp_tej.dta", replace
restore

keep if ym == "2025/12"
* merged banks are counted under the surviving bank
replace bank = 5843 if inlist(bank, 2886, 2824)
replace bank = 5836 if inlist(bank, 5850, 2842)
* drop agricultural bank, export-import bank, internet-only banks
drop if inlist(bank, 81, 28944, 6030, 2889)
* eight public banks
gen public = inlist(bank, 5858, 5857, 5854, 5844, 5838, 2801, 5843, 2834)
quietly tab bank
display _n "number of banks = " r(r) "   (should be 34)"
quietly summarize loan
scalar TOT = r(sum)
display "total loans of sample banks (100 million NTD) = " %10.1f TOT/1e5
collapse (sum) loan, by(bank fid public)
save "tmp_bankfirm.dta", replace

* loan totals by bank group (denominator for group shares)
preserve
    collapse (sum) loan, by(public)
    rename loan grp_tot
    save "tmp_grptot.dta", replace
restore

collapse (sum) loan, by(fid)
save "tmp_firmloan.dta", replace

*======================================================================
* 2. Firms: emissions, 2025 financials, industry flags
*======================================================================
use "A_panel_2225_1217v4.dta", clear

* latest available Taiwan scope 1+2 emission
preserve
    keep if !missing(s12_tw)
    bysort code (year): keep if _n == _N
    keep code s12_tw year
    rename s12_tw E
    rename year   E_year
    save "tmp_E.dta", replace
restore

keep if year == 2025
keep code firm_name ind ebit icr
merge 1:1 code using "tmp_E.dta", nogen keep(master match)
rename code fid
merge 1:1 fid using "tmp_tej.dta",      nogen keep(master match)
merge 1:1 fid using "tmp_firmloan.dta", nogen keep(master match)
replace loan = 0 if missing(loan)

* industries not covered by the carbon fee (telecom, waste, water, etc.)
gen eligible = !inlist(tejc, "23K3", "25A", "99L2", "23G5")

* high carbon-leakage industries (TEJ code prefixes); ind == 20 is the
* TSE "computer and peripheral" industry in A_panel_2225_1217.dta
gen hl = (ind == 20)
foreach c in 20A 11A 11C 13C 17B 17F 17Z 12B 16 19A 19B 13A 13B 14A 14C 18 23B2 23B3 23C4 23C6 23C7 23C8 {
    replace hl = 1 if substr(tejc, 1, length("`c'")) == "`c'"
}

* fee payers
keep if !missing(E) & E >= $K & eligible == 1
display _n "fee payers = " _N "   (should be 125)"
count if hl == 1
display "of which high carbon-leakage = " r(N)

*======================================================================
* 3. Scenarios
*======================================================================
gen exist    = (ebit <= 0 | icr < 1)
gen interest = ebit / icr if exist == 0

foreach p in 100 300 1500 {
    gen cost`p' = (E - $K) * `p' / 1000
}
replace cost100 = E * 0.2 * 100 / 1000 if hl == 1

foreach p in 100 300 1500 {
    gen icr`p' = (ebit - cost`p') / interest
    gen new`p' = (exist == 0 & icr`p' < 1)
}
gen pstar = (ebit - interest) * 1000 / (E - $K) if exist == 0

*--- Table 4 -----------------------------------------------------------
display _n "=== TABLE 4: firms, loans (100 million NTD), share of sample-bank loans (%), loss upper bound at LGD 25% / 45% / 60%"
display "scenario        firms      loans   share%   LGD25   LGD45   LGD60"
foreach s in exist new100 new300 new1500 {
    quietly count if `s' == 1
    local n = r(N)
    quietly summarize loan if `s' == 1
    local L = r(sum) / 1e5
    display %-12s "`s'" %8.0f `n' %11.1f `L' %9.2f 100 * `L' * 1e5 / TOT ///
        %8.1f `L' * 0.25 %8.1f `L' * $LGD %8.1f `L' * 0.60
}
display "(should be: exist 37 / 2815.9 / 6.37;  new1500 5 / 245.4 / 0.56 / LGD45 110.4)"

display _n "=== Break-even rates at or below 1,500 NTD (should be: 522 689 793 945 984)"
* (firm-level data are TEJ data: kept in stress_firms.csv, which is
*  not public; the log shows only the break-even rates up to 1,500 NTD,
*  without firm codes)
sort pstar
list pstar if exist == 0 & pstar <= 1500, noobs

* firm-level file
save "tmp_fp.dta", replace
sort pstar
outsheet fid firm_name ind hl E E_year ebit icr exist interest ///
    cost100 cost300 cost1500 icr300 icr1500 new1500 pstar loan ///
    using "stress_firms.csv", comma replace

*======================================================================
* 4. Exposure by bank group (public vs private) at 1,500 NTD
*======================================================================
use "tmp_fp.dta", clear
keep fid exist new1500
merge 1:m fid using "tmp_bankfirm.dta", keep(match) nogen
gen exist_loan = loan * (exist == 1)
gen new_loan   = loan * (new1500 == 1)
collapse (sum) exist_loan new_loan, by(public)
merge 1:1 public using "tmp_grptot.dta", nogen
gen exist_pct = 100 * exist_loan / grp_tot
gen new_pct   = 100 * new_loan   / grp_tot
foreach v in exist_loan new_loan grp_tot {
    replace `v' = `v' / 1e5
}
display _n "=== BANK GROUP (public = 1: eight public banks), 100 million NTD"
format exist_loan new_loan grp_tot %10.1f
format exist_pct new_pct %6.2f
list public grp_tot exist_loan exist_pct new_loan new_pct, noobs
display "(should be: new_loan public 183.9 (0.61%), private 61.5 (0.44%))"

*======================================================================
* 5. Exposure curve, fee rate 0-3,000 NTD in steps of 5  (Figure 3)
*======================================================================
use "tmp_fp.dta", clear
keep fid exist pstar
merge 1:m fid using "tmp_bankfirm.dta", keep(master match) nogen
egen tagf = tag(fid)
tempname h
postfile `h' fee nfirm loan_all loan_pub loan_pri using "curve.dta", replace
forvalues p = 0(5)3000 {
    quietly count if tagf == 1 & exist == 0 & pstar <= `p'
    local n = r(N)
    quietly summarize loan if exist == 0 & pstar <= `p' & public == 1
    local a = r(sum) / 1e5
    quietly summarize loan if exist == 0 & pstar <= `p' & public == 0
    local b = r(sum) / 1e5
    post `h' (`p') (`n') (`a' + `b') (`a') (`b')
}
postclose `h'

use "curve.dta", clear
outsheet using "curve.csv", comma replace
display _n "=== CURVE checkpoints"
format loan_all loan_pub loan_pri %8.1f
list if inlist(fee, 500, 1000, 1500, 1800, 1815, 2000, 2050, 2500, 3000), noobs
display "(should be: 1000-1810 -> 5 firms 245.4; 1815 -> 6 firms 640.0; 2050 -> 8 firms 866.5; 3000 -> 9 firms 884.5)"

* Figure 3 is drawn by make_figures.do from curve.dta

*--- clean up temporary files
foreach f in tmp_tej tmp_bankfirm tmp_grptot tmp_firmloan tmp_E tmp_fp {
    capture erase "`f'.dta"
}

log close
