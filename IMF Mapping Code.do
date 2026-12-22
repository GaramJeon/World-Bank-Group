	
*******************************************************
* IMF Fiscal Rules (1985–2024) -> Mapping Template
* Clean + Re-runnable do-file
* Last updated: 2026-02-25
*******************************************************

clear all
set more off

*========================
* 0) Paths (edit if needed)
*========================
global ROOT   "C:\Users\wb645268\OneDrive - WBG\Desktop"
global IMF_XLS "Publication - IMF FAD Fiscal Rules Dataset 1985-2024 Update (1).xlsx"
global FP_DTA  "FP_Classification_Table.dta"

cd "$ROOT"

*========================
* 1) Import IMF Rules sheet
*========================
import excel using "C:\Users\wb645268\OneDrive - WBG\Desktop\Publication - IMF FAD Fiscal Rules Dataset 1985-2024 Update (1).xlsx", ///
    sheet("Rules") cellrange(A2) firstrow clear

* Drop completely empty variables (important: Rules has many blank columns)
ds
foreach v of varlist `r(varlist)' {
    quietly count if !missing(`v')
    if r(N)==0 drop `v'
}

*========================
* 2) Standardize keys: year / iso3 / ifs_code (by varlabel)
*========================
ds, has(varlabel "year")
local yvar `r(varlist)'
rename `yvar' year

ds, has(varlabel "ccode")
local cvar `r(varlist)'
rename `cvar' iso3

ds, has(varlabel "ifscode")
local ivar `r(varlist)'
rename `ivar' ifs_code

drop if missing(year)
replace iso3 = upper(trim(iso3))

* Save a clean IMF rules base (optional checkpoint)
tempfile imf_rules
save `imf_rules', replace

*========================
* 3) Prepare FP classification table (iso3 key)
*    (Only needed once, but kept here as re-runnable)
*========================
confirm file "C:\Users\wb645268\OneDrive - WBG\Desktop\FP_Classification_Table.dta"
preserve
use "C:\Users\wb645268\OneDrive - WBG\Desktop\FP_Classification_Table.dta", clear

* If FP table has "code" as ISO3, standardize to iso3
capture confirm variable iso3
if _rc {
    capture confirm variable code
    if !_rc rename code iso3
}

replace iso3 = upper(trim(iso3))

tempfile fp_iso3
save `fp_iso3', replace
restore

*========================
* 4) Merge FP classifications onto IMF rules
*========================
use "C:\Users\wb645268\OneDrive - WBG\Desktop\IMF_rules_clean.dta", clear
merge m:1 iso3 using `fp_iso3'
drop if _merge==2
drop _merge

*========================
* 5) Core mapping
*    - debt_rule: use G ( "-" / "1" )
*    - budget_rule: use F ( "-" / "1" )
*========================
* Debt rule
capture confirm variable debt_rule
if _rc gen debt_rule = .
else replace debt_rule = .

replace debt_rule = 1 if G=="1"
replace debt_rule = 0 if G=="-"

* Budget balance rule
capture confirm variable budget_rule
if _rc gen budget_rule = .
else replace budget_rule = .

replace budget_rule = 1 if F=="1"
replace budget_rule = 0 if F=="-"

*========================
* 6) Escape clause (short names) + copy to BBR columns
*    - debt_escape      (conditions)
*    - debt_escape_act  (activation procedures)
*========================
* debt_rule_escape_clause was created earlier in your workflow (renamed from BM)
capture confirm variable debt_rule_escape_clause
if !_rc rename debt_rule_escape_clause debt_escape

* BL = activation procedures
capture confirm variable BL
if !_rc rename BL debt_escape_act

* Copy debt escape to BBR escape (rule-level split not available -> replicate)
capture confirm variable bbr_escape
if _rc gen bbr_escape = debt_escape
else replace bbr_escape = debt_escape

capture confirm variable bbr_escape_act
if _rc gen bbr_escape_act = debt_escape_act
else replace bbr_escape_act = debt_escape_act

*========================
* 7) Implement year + changes
*========================
capture drop Debt_rule_implement_year
bysort iso3 (year): egen Debt_rule_implement_year = min(cond(debt_rule==1, year, .))

capture drop debt_rule_changes
bysort iso3 (year): gen debt_rule_changes = (debt_rule != debt_rule[_n-1]) if _n>1
replace debt_rule_changes = 0 if missing(debt_rule_changes)

*========================
* 8) Cyclically-adjusted target flag (BX)
*    BX values: "-", "0", "1", ".5"  -> treat ".5" as 1 (flag)
*========================
capture drop cyclically_adjusted_target
gen cyclically_adjusted_target = .
replace cyclically_adjusted_target = 1 if inlist(BX,"1",".5")
replace cyclically_adjusted_target = 0 if inlist(BX,"0","-")

*========================
* 9) Suspension (CO = Year Suspended Until)
*========================
capture drop susp_until
gen susp_until = real(CO)

capture confirm variable bbr_suspension
if _rc gen bbr_suspension = susp_until
else replace bbr_suspension = susp_until

capture confirm variable debt_rule_suspension
if _rc gen debt_rule_suspension = susp_until
else replace debt_rule_suspension = susp_until

*========================
* 10) Variables to keep as headers only (blank)
*     (per your instruction)
*========================
capture confirm variable debt_target_national
if _rc gen debt_target_national = .
else replace debt_target_national = .

capture confirm variable debt_target_supernational
if _rc gen debt_target_supernational = .
else replace debt_target_supernational = .

capture confirm variable bb_target_national
if _rc gen bb_target_national = .
else replace bb_target_national = .

capture confirm variable bb_target_supernational
if _rc gen bb_target_supernational = .
else replace bb_target_supernational = .

capture confirm variable net_debt_target
if _rc gen net_debt_target = .
else replace net_debt_target = .

capture confirm variable Details
if _rc gen Details = ""
else replace Details = ""

* legal basis not found in Rules sheet -> keep blank header
capture confirm variable debt_rule_legal_basis
if _rc gen debt_rule_legal_basis = ""
else replace debt_rule_legal_basis = ""

*========================
* 11) Country name column for template
*========================
capture confirm variable Country_name
if _rc {
    capture confirm variable country
    if !_rc rename country Country_name
}

*========================
* 12) Order columns (template-friendly)
*========================
order year Country_name iso3 debt_rule budget_rule ///
      Debt_rule_implement_year debt_rule_changes ///
      debt_target_national debt_target_supernational ///
      bb_target_national bb_target_supernational ///
      Details net_debt_target ///
      debt_rule_legal_basis ///
      debt_escape debt_escape_act ///
      bbr_escape bbr_escape_act ///
      bbr_suspension debt_rule_suspension ///
      cyclically_adjusted_target

*========================
* 13) Save outputs
*========================
save "$ROOT\IMF_mapping_template_ready.dta", replace

export excel using "$ROOT\IMF_mapping_template_ready.xlsx", ///
    firstrow(variables) replace

*******************************************************
* End
*******************************************************