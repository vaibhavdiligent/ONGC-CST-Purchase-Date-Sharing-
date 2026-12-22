"""ZSDS_CUST_TMPL_DOWNLOAD (ZBP_CREATE_CUST): the Credit Management view of a new customer.

Request of 18.12.2026 (P. Sharma): a customer created with the program gets BP
role UKM000, the credit check rule of its region and a credit limit of 1 -
sold-to party and payer account groups, and the doctors. Class LCL_CREDIT_VIEW.
What must hold:

  - it runs after the customer is saved and can never cost the customer: a
    refusal is a warning on the row;
  - the rule is the one the request names, and no rule means no view;
  - a limit the segment has is not written over;
  - "created" is said from what SAP holds after the save.

    python3 tools/audit_credit_view.py
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SRC = open(os.path.join(ROOT, 'src/zsds_cust_tmpl_download.prog.abap'), encoding='utf-8').read()
m = re.search(r'CLASS lcl_credit_view IMPLEMENTATION\.(.*?)\nENDCLASS\.', SRC, re.S)
if not m:
    print('LCL_CREDIT_VIEW not found - a new customer gets no Credit Management view (request of 18.12.2026)')
    sys.exit(1)
C = m.group(1)
bad = []


def meth(name):
    mm = re.search(r'METHOD %s\.(.*?)\n  ENDMETHOD\.' % re.escape(name), C, re.S)
    return mm.group(1) if mm else ''


def need(what, pat, text):
    if not re.search(pat, text, re.S):
        bad.append(what)


R, X, P = meth('rule_of'), meth('extend'), meth('preview')
need('the doctors do not get check rule Z04', r"IF iv_ktokd = 'ZDOC' OR iv_ktokd = 'ZDOD' OR iv_ktokd = 'ZDOF'\.\s*\n\s*ev_rule = 'Z04'\.", R)
need('India does not get check rule 03', r"WHEN 'IN'\.\s*\n\s*ev_rule = '03'\.", R)
need('US, SAGA, Europe, Australia, Dubai, Kenya, Morocco and QCIL do not all get check rule Z05 (P. Sharma, 19.12.2026)',
     r"WHEN 'CI' OR 'EX' OR 'IV' OR 'ZA' OR 'EU'[^\n]*\n\s*OR 'AU' OR 'AE' OR 'KE' OR 'MA' OR 'UG'\.[^\n]*\n\s*ev_rule = 'Z05'\.", R)
need('a region without a rule gets one', r"WHEN OTHERS\.\s*\n\s*ev_why = \|no credit check rule is named", R)
need('an account group SAP does not take as payer gets the credit view (TPAKD, function RG - confirmed 19.12.2026)',
     r"FROM tpakd\s*\n\s*WHERE ktokd = @iv_ktokd AND parvw = 'RG'\s*\n\s*INTO @lv_is\.\s*\n"
     r"\s*IF sy-subrc <> 0 OR lv_is = abap_false\.\s*\n\s*ev_why = ", R)
need('the risk class is not 001 (P. Sharma, 19.12.2026: "001 - High Risk customer for all customers")',
     r"gc_risk\s+TYPE ukm_risk_class VALUE '001'", SRC)
need('the risk class is not written to the credit profile',
     r"IF lv_risk IS NOT INITIAL\.\s*\n\s*ls_cms-risk_class = lv_risk\.", X)
need('a risk class that does not exist in the system stops the credit profile, or is written',
     r"value_ok\( iv_tab = 'UKMBP_CMS' iv_fld = 'RISK_CLASS' iv_val = CONV string\( lv_risk \) \) = abap_false\."
     r"(?:(?!ENDIF).)*CLEAR lv_risk\.", X)
need('the risk class SAP holds after the save is not read again',
     r"DATA\(lv_risknow\) = lo_cfg->stored_risk\( iv_partner \)\.\s*\n\s*IF lv_risk IS NOT INITIAL AND lv_risknow <> lv_risk\.", X)
need('a customer without a rule gets a credit view', r"IF lv_rule IS INITIAL\.\s*\n\s*io_log->add\((?:(?!\)\.).)*not created(?:(?!ENDIF).)*RETURN\.", X)
need('a check rule that does not exist in the system is written',
     r"value_ok\( iv_tab = 'UKMBP_CMS' iv_fld = 'CHECK_RULE' iv_val = CONV string\( lv_rule \) \) = abap_false\.(?:(?!ENDIF).)*RETURN\.", X)
need('the role is not UKM000', r"gc_role\s+TYPE bu_role VALUE 'UKM000'", SRC)
need('the default credit limit is not 1', r"gc_limit TYPE ty_dec\s+VALUE 1[.,]", SRC)
need('the role is sent although the partner has it',
     r"IF lo_cfg->has_role\( iv_partner = iv_partner iv_role = gc_role \) = abap_false\.\s*\n\s*ls_cv-partner-header-object_task", X)
need('a refusal of the role is an error of the row - the customer that was created shows as failed',
     r"DATA\(lo_own\)\s*= NEW lcl_log\( \)\.\s*\n\s*DATA\(lo_cvis\) = NEW lcl_cvis\( lo_own \)\.", X)
need('the check rule is not written to the credit profile', r"lo_bp->get_bp_cms\( IMPORTING es_bp_cms = ls_cms \)\.\s*\n\s*ls_cms-check_rule = lv_rule\.", X)
need('a limit the segment has is written over', r"IF ls_sgm-credit_limit IS INITIAL\.\s*\n\s*ls_sgm-credit_limit\s*= gc_limit\.", X)
# ---- 22.12.2026 (CRS, customers 147357 / 147358): role UKM000 created, no credit segment and no limit. The
# segment was asked of the row's company code only; the MDM team creates customers without company code data.
S, T = meth('segment'), meth('try_area')
need('the credit segment is not looked for in the company code of the row first', 
     r"IF iv_bukrs IS NOT INITIAL\.\s*\n\s*SELECT SINGLE kkber FROM t001 WHERE bukrs = @iv_bukrs INTO @lv_kkber\.", S)
need('a row without company code gets no credit limit: the sales area\'s credit control area (TVTA) is not asked',
     r"IF ev_sgmnt IS INITIAL AND iv_vkorg IS NOT INITIAL\.\s*\n\s*CLEAR lv_kkber\.\s*\n\s*SELECT SINGLE kkber FROM tvta"
     r"\s*\n\s*WHERE vkorg = @iv_vkorg AND vtweg = @iv_vtweg AND spart = @iv_spart\s*\n\s*INTO @lv_kkber\.", S)
need('the company code of the sales organization (TVKO) is not asked for the credit control area',
     r"SELECT SINGLE bukrs FROM tvko WHERE vkorg = @iv_vkorg INTO @lv_bukrs\.\s*\n\s*"
     r"IF sy-subrc = 0 AND lv_bukrs IS NOT INITIAL AND lv_bukrs <> iv_bukrs\.\s*\n\s*CLEAR lv_kkber\.\s*\n\s*"
     r"SELECT SINGLE kkber FROM t001 WHERE bukrs = @lv_bukrs INTO @lv_kkber\.", S)
if len(re.findall(r"INTO @lv_kkber\.\s*\n\s*IF sy-subrc <> 0\.\s*\n\s*CLEAR lv_kkber\.", S)) < 3:
    bad.append('a read of the credit control area that finds nothing leaves the area read before in the variable')
need('a credit control area without a credit segment is taken, or the next place is not tried',
     r"cv_sgmnt = lcl_cfg=>get\( \)->segment_of\( iv_kkber \)\.\s*\n\s*IF cv_sgmnt IS NOT INITIAL\.\s*\n\s*"
     r"cv_how = [^\n]*\n\s*RETURN\.\s*\n\s*ENDIF\.", T)
need('a segment found earlier is replaced by a later place', r"^\s*IF cv_sgmnt IS NOT INITIAL\.\s*\n\s*RETURN\.", T)
need('the sales area of the row is not handed to the credit view',
     r"lcl_credit_view=>extend\((?:(?!\)\.).)*iv_bukrs\s*= lv_bukrs\s*\n\s*iv_vkorg\s*= lv_vkorg\s*\n\s*"
     r"iv_vtweg\s*= lv_vtweg\s*\n\s*iv_spart\s*= lv_spart \)\.", SRC)
need('the test run does not say where the credit limit will go, or that there will be none',
     r"lcl_credit_view=>preview\((?:(?!\)\.).)*iv_vkorg = lv_vkorg(?:(?!\)\.).)*iv_spart = lv_spart \)\.", SRC)
need('a view created without a credit limit does not say why no credit segment was found',
     r"WITHOUT a credit limit - no credit segment found: \{ lv_nosg \}", X)
need('a failed save of the credit profile is not seen (classic exception of SAVE_ALL)',
     r"lo_factory->save_all\( EXPORTING\s+i_upd_task = abap_false\s*\n\s*EXCEPTIONS OTHERS\s*= 1 \)\.\s*\n\s*IF sy-subrc <> 0\.", X)
need('"created" is said without reading the check rule again',
     r"SELECT SINGLE check_rule FROM ukmbp_cms WHERE partner = @iv_partner INTO @lv_rnow\.(?:(?!ENDMETHOD).)*"
     r"OR lv_rnow <> lv_rule\.(?:(?!ENDIF).)*RETURN\.", X)
need('"created" is said without reading the limit again',
     r"IF lv_set = abap_true AND \( lv_fnd = abap_false OR lv_lnow <> gc_limit \)\.(?:(?!ENDIF).)*RETURN\.", X)
if re.search(r"iv_type = 'E'", X):
    bad.append('LCL_CREDIT_VIEW writes an error on the row - the customer is created; what the credit view lacks is a warning')
if re.search(r"^\s*(INSERT|UPDATE|MODIFY|DELETE)\s+(FROM\s+)?(ukmbp_cms|ukmbp_cms_sgm|but100)\b", C, re.M | re.I):
    bad.append('LCL_CREDIT_VIEW writes a table itself - the role goes through CL_MD_BP_MAINTAIN, credit data through CL_UKM_FACADE')
need('a test run does not say what would be done', r"would be created: check rule \{ lv_rule \}", P)
need('the credit view is not created after the customer is saved (creation only, productive run)',
     r"IF lv_ok = abap_true AND lv_task = gc_i AND p_crt = abap_true\.\s*\n\s*IF p_test = abap_true\.\s*\n"
     r"\s*lcl_credit_view=>preview\((?:(?!ENDIF).)*ELSEIF lv_kunnr IS NOT INITIAL\.\s*\n\s*lcl_credit_view=>extend\(", SRC)
at_post = SRC.find('DATA(lv_ok) = mo_cvis->post( is_data  = ls_cvis')
at_view = SRC.find('lcl_credit_view=>extend(')
if at_post < 0 or at_view < at_post:
    bad.append('the credit view is built before the customer is posted - a refusal would cost the customer')

if bad:
    print(f'{len(bad)} problem(s):')
    for b in bad:
        print('  -', b)
    sys.exit(1)
print('clean - a new customer of a payer account group, or a doctor, gets role UKM000, the check rule of its '
      'region, risk class 001 and a credit limit of 1 after it is saved; a refusal is a warning, and "created" is '
      'what SAP holds')
