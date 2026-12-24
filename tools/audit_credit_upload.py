"""The credit limit template of ZSDS_CUST_TMPL_DOWNLOAD keeps clear of old faults.

The credit tab of the retired ZSDS_CUST_MASS_UPLOAD (R5) had three, found
against Cipla's real file "1Customer change Credit limit.xlsb":

  1. the partner was CONV bu_partner( kunnr ) - the customer number taken
     for the business partner number, which holds only where the grouping
     gives both the same number;
  2. KLIMG, which holds X on every row of the file, was read as an amount -
     X becomes 0 and the main segment's limit would be set to zero;
  3. NO CHANGE in payment terms, customer group 3 and interest was sent to
     SAP as a value.

And one SAP behaviour: where a credit limit change needs approval, SAP keeps
the old limit - a run that does not read the limit back reports a change
that did not happen.

    python3 tools/audit_credit_upload.py
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
FULL = open(os.path.join(ROOT, 'src/zsds_cust_tmpl_download.prog.abap'), encoding='utf-8').read()
start = FULL.find('CLASS lcl_credit IMPLEMENTATION.')
if start < 0:
    sys.exit('LCL_CREDIT is not in ZSDS_CUST_TMPL_DOWNLOAD any more - update this audit')
SRC = FULL[start:FULL.index('\nENDCLASS.', start)]
fail = []

if re.search(r'CONV\s+bu_partner\(\s*iv_kunnr\s*\)', SRC, re.I):
    fail.append('the customer number is used as the business partner number - read the partner '
                'from CVI_CUST_LINK')
if 'mo_cfg->cust_bp( lv_kunnr )' not in SRC:
    fail.append('the business partner is not read from the CVI link (LCL_CFG=>CUST_BP)')
m = re.search(r"amount\( EXPORTING iv_in = lv_klimg IMPORTING ev_dec = lv_tot ev_ok = lv_okt \)"
              r"[\s\S]*?IF lv_okt = abap_true\.\s*\n\s*post_credit\(", SRC)
if not m:
    fail.append('KLIMG is not checked for being an amount before it is written to the main segment '
                '(the file holds X there)')
for v in ('lv_zterm', 'lv_kvgr3', 'lv_int'):
    if not re.search(rf'IF no_change\( {v} \) = abap_true\.\s*\n\s*CLEAR {v}\.', SRC):
        fail.append(f'{v}: NO CHANGE is not recognised - it would be sent to SAP as a value')
if 'stored_limit( EXPORTING' not in SRC or SRC.count('stored_limit( EXPORTING') < 2:
    fail.append('the limit is not read back after the save - a limit kept back for approval would '
                'be reported as changed')

# ---- 22.12.2026 (CRS, customer 147357, file "credit mass.xlsx"): limit and risk class saved, but "Payment terms /
# interest not written - the customer is in 0 company code(s) of credit control area 1000". The company code had
# to be one whose own credit control area (T001-KKBER) is the row's; the area is also assigned by sales area, a
# customer with one company code needs no choice, and one without company code has its payment terms in the
# sales area.
pm = re.search(r'METHOD post_master\.(.*?)\n  ENDMETHOD\.', SRC, re.S)
PM = pm.group(1) if pm else ''


def need(what, pat):
    if not re.search(pat, PM, re.S):
        fail.append(what)


need('a customer with one company code does not get its payment terms there unless the company code\'s own credit '
     'control area is the row\'s', r"IF lines\( lt_b \) = 1\.\s*\n\s*lv_bukrs = lt_b\[ 1 \]\.\s*\n\s*"
     r"ELSEIF lines\( lt_n \) = 1\.\s*\n\s*lv_bukrs = lt_n\[ 1 \]\.")
need('the credit control area of the sales areas (TVTA) is not asked for the company code of the row',
     r"SELECT SINGLE kkber FROM tvta\s*\n\s*WHERE vkorg = @ls_sa-vkorg AND vtweg = @ls_sa-vtweg AND spart = "
     r"@ls_sa-spart\s*\n\s*INTO @lv_sakk\.\s*\n\s*IF sy-subrc <> 0\.\s*\n\s*CLEAR lv_sakk\.")
need('the sales area of one row of the loop is judged with the credit control area read for the one before',
     r"CLEAR: lv_sakk, lv_sabk\.")
need('between two company codes of the customer one is taken without the credit control area deciding it',
     r"ELSE\.\s*\n\s*mo_log->add\([^.]*iv_type = 'E'[^.]*\n[^.]*the customer is in company codes")
# 23.12.2026 (CRS, customer 147357): "payment terms exist in both company data and sales data ... updated in
# company data but not in sales data" - Z175 in company code 1000, Z172 left in the sales area. Both are written;
# finance confirmed one sales area under a credit control area.
need('the payment terms of the sheet are written to the company code only - the sales data keep the old terms',
     r"CLEAR lv_zsale\.\s*\n\s*lv_zsale = xsdbool\( lv_zterm IS NOT INITIAL \)\.\s*\n\s*"
     r"IF lv_zterm IS NOT INITIAL OR lv_ind IS NOT INITIAL OR lv_rem = abap_true\.")
# P. Sharma, 23.12.2026: "The payment terms must be updated across all already extended customer sales areas that
# belong to the Credit Control Area specified in the upload file."
need('payment terms and customer group 3 do not go to every sales area of the credit control area of the row',
     r"IF lv_zsale = abap_true OR lv_kvgr3 IS NOT INITIAL\..*?LOOP AT lt_sk INTO ls_sa\.\s*\n\s*CLEAR ls_sale\..*?"
     r"IF lv_zsale = abap_true\.\s*\n\s*ls_sale-data-zterm\s*= lv_zterm\.\s*\n\s*ls_sale-datax-zterm = abap_true\.\s*\n"
     r"\s*ENDIF\.\s*\n\s*IF lv_kvgr3 IS NOT INITIAL\.\s*\n\s*ls_sale-data-kvgr3\s*= lv_kvgr3\.\s*\n\s*"
     r"ls_sale-datax-kvgr3 = abap_true\.\s*\n\s*ENDIF\.\s*\n\s*APPEND ls_sale TO lt_sale\.")
need('what was written to the sales data is not said in the result list',
     r"IF lt_sk IS NOT INITIAL\.\s*\n\s*mo_log->add\([^.]*\{ lv_swhat \} go to \{ lines\( lt_sk \) \} sales area\(s\)")
if len(re.findall(r'^\s*lv_zsale\s*=', PM, re.M)) != 1:
    fail.append('LV_ZSALE is set in more than one place')
need('which credit control area a sales area belongs to is not read as SAP reads it for an order: the customer\'s own '
     '(KNVV), the sales area\'s (TVTA), the company code\'s (T001)',
     r"SELECT SINGLE kkber FROM knvv\s*\n\s*WHERE kunnr = @iv_kunnr AND vkorg = @ls_sa-vkorg AND vtweg = @ls_sa-vtweg "
     r"AND spart = @ls_sa-spart\s*\n\s*INTO @lv_sakk\..*?IF lv_sakk IS INITIAL\.\s*\n\s*SELECT SINGLE kkber FROM tvta"
     r".*?IF lv_sakk IS INITIAL AND lv_sabk IS NOT INITIAL\.\s*\n\s*SELECT SINGLE kkber FROM t001 WHERE bukrs = @lv_sabk "
     r"INTO @lv_sakk\.")
if len(re.findall(r"INTO @lv_sakk\.\s*\n\s*IF sy-subrc <> 0\.\s*\n\s*CLEAR lv_sakk\.", PM)) < 3:
    fail.append('a read of the credit control area that finds nothing leaves the one read before in LV_SAKK')
need('a sales area that has a credit control area of its own, another one, is taken for the row\'s; or the only '
     'sales area without any is refused',
     r"IF lt_sk IS INITIAL AND lines\( lt_s \) = 1 AND lv_nokk = 1\.\s*\n\s*lt_sk\s*= lt_s\.\s*\n\s*lv_taken = abap_true\.")
need('a sales area taken without a credit control area is not said to be',
     r"WHEN lv_taken = abap_true\s*\n\s*THEN ` - the customer's only sales area")
need('nothing is said when none of the sales areas belongs to the credit control area',
     r"ELSE\.\s*\n(?:\s*\"[^\n]*\n)*\s*mo_log->add\([^.]*\n[^.]*\n[^.]*not written to the sales data - none of the "
     r"customer's\s*\| &&\s*\n\s*\|sales areas belongs to credit control area")
need('a customer without a sales area is refused its payment terms although the company code takes them',
     r"IF lv_zsale = abap_true AND lv_bukrs IS INITIAL\.\s*\n\s*mo_log->add\([^.]*iv_type = 'E'.*?"
     r"ELSEIF lv_zsale = abap_true\.\s*\n\s*mo_log->add\([^.]*iv_type = 'I'")
need('the sales lines of the customer before are sent again (LT_SALE / LS_SALE not cleared)',
     r"CLEAR: lt_sale, ls_sale, lv_zdone\.")
need('the count of sales areas without credit control area is carried over from the customer before',
     r"DATA lv_nokk TYPE i\.\s*\n\s*CLEAR lv_nokk\.")
need('the company code line of the customer before is used again (work area not cleared)',
     r"DATA ls_comp TYPE cmds_ei_company\.\s*\n\s*CLEAR ls_comp\.")

# ---- 23.12.2026 (CRS, customer 147357): REMOVE in the interest column - "we get requests to remove Z1 interest
# indicator & interest cycle as well" - was looked up as an indicator: "Interest indicator REMOVE does not
# exist", and the row's payment terms and customer group 3 were not written either.
need('REMOVE in the interest column is not read as "empty the interest indicator and cycle"',
     r"IF to_upper\( lv_ind \) = 'REMOVE' OR to_upper\( lv_ind \) = 'DELETE'\.\s*\n\s*lv_rem = abap_true\.\s*\n\s*"
     r"CLEAR: lv_ind, lv_cyc\.")
need('a removal of the row before is repeated for this row (LV_REM not cleared)', r"CLEAR: lv_ind, lv_cyc, lv_rem\.")
need('a row that only removes the interest indicator sends nothing to the company code',
     r"IF lv_zterm IS NOT INITIAL OR lv_ind IS NOT INITIAL OR lv_rem = abap_true\.")
need('the removal does not empty both the interest indicator and the interest cycle with their change flags',
     r"IF lv_rem = abap_true\.\s*\n(?:\s*\"[^\n]*\n)*\s*CLEAR: ls_comp-data-vzskz, ls_comp-data-zinrt\.\s*\n\s*"
     r"ls_comp-datax-vzskz = abap_true\.\s*\n\s*ls_comp-datax-zinrt = abap_true\.")
need('"removed" is not checked against what SAP holds after the save',
     r"IF lv_posted = abap_true AND p_test = abap_false AND lv_rem = abap_true AND lv_bukrs IS NOT INITIAL\.(?:(?!ENDMETHOD).)*"
     r"SELECT SINGLE vzskz FROM knb1 WHERE kunnr = @iv_kunnr AND bukrs = @lv_bukrs INTO @lv_vnow\.\s*\n\s*"
     r"IF sy-subrc = 0 AND lv_vnow IS NOT INITIAL\.")

# ---- 24.12.2026 (CRQ, customer 144302 / BP 1038420): "the interest indicator Z1 is getting updated whereas interest
# cycle 1 is not". ADD alone set the indicator and left the cycle. MDM: "ADD always means interest indicator Z1 along
# with interest cycle 1".
need('ADD alone does not set interest cycle 1 with interest indicator Z1',
     r"IF to_upper\( lv_ind \) = 'ADD'\.\s*\n\s*lv_ind = 'Z1'\.\s*\n\s*IF lv_cyc IS INITIAL\.\s*\n\s*lv_cyc = '1'\.\s*\n\s*ENDIF\.")
if re.search(r"the interest cycle is left as it is", SRC):
    fail.append('ADD alone is still said to leave the interest cycle as it is')
need('the interest cycle read from the cell is not written with its change flag',
     r"IF lv_cyc IS NOT INITIAL AND lv_cyc CO '0123456789'\.\s*\n\s*ls_comp-data-zinrt\s+= lv_cyc\.\s*\n\s*"
     r"ls_comp-datax-zinrt = abap_true\.")
need('the result list does not say which interest cycle goes to the company code',
     r"\|, with interest cycle \{ lv_cyc \}\|")
need('the interest cycle is not checked against what SAP holds after the save',
     r"IF lv_posted = abap_true AND p_test = abap_false AND lv_ind IS NOT INITIAL AND lv_bukrs IS NOT INITIAL\s*\n\s*"
     r"AND lv_cyc IS NOT INITIAL AND lv_cyc CO '0123456789'\.(?:(?!ENDMETHOD).)*CLEAR: lv_znow, lv_zwant\.\s*\n\s*"
     r"lv_zwant = lv_cyc\.\s*\n\s*SELECT SINGLE zinrt FROM knb1 WHERE kunnr = @iv_kunnr AND bukrs = @lv_bukrs INTO @lv_znow\.\s*\n\s*"
     r"IF sy-subrc <> 0 OR lv_znow <> lv_zwant\.")

if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
print('clean - the partner comes from the CVI link, KLIMG must be an amount, NO CHANGE changes '
      'nothing, the limit is read back after the save, and payment terms / interest / customer group 3 go to '
      'the customer\'s company code and sales area - the only one, or the one of the credit control area')
