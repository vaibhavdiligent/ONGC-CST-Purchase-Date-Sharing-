"""ZSD_MMS_DOC_UPLD (doctor master for MMS) creates its doctors as business partners.

QA 02.12.2026: "customer not getting created". The file was comma-separated
and the program split at '|' only; and CMD_EI_API=>MAINTAIN_BAPI, put in for
XD01 on 30.06.2026, does not create a customer in S/4HANA.

    python3 tools/cipla/audit_mms_doc.py
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
RAW = open(os.path.join(ROOT, 'src/zsd_mms_doc_upld.prog.abap'), encoding='utf-8').read()
SRC = '\n'.join(re.sub(r'(?<![`|\'])\s"\s.*$', '', l) for l in RAW.split('\n')
                if not l.lstrip().startswith(('*', '"')))
fail = []


def need(what, pat):
    if not re.search(pat, SRC, re.S):
        fail.append(what)


if re.search(r'cmd_ei_api=>maintain_bapi', SRC, re.I):
    fail.append('CMD_EI_API=>MAINTAIN_BAPI is called - it does not create a customer in S/4HANA')
if re.search(r'cmd_ei_api=>get_number', SRC, re.I):
    fail.append('a customer number is drawn with CMD_EI_API=>GET_NUMBER whether a customer is created or not')
need('doctors are not created through the business partner API', r'cl_md_bp_maintain=>maintain\(')
need('the doctor is not created with its partner (create calls POST with IV_CREATE = X)',
     r'METHOD create\..*?post\( EXPORTING is_doc = ls_doc iv_create = abap_true')
need('a comma-separated file is split at "|" only - every value lands in the first column',
     r"IF lv_data CA '\|'\.\s*\n\s*SPLIT lv_data AT '\|' INTO TABLE lt_val\.\s*\n\s*ELSE\.")
need('the CR of a Windows line end stays in the last column',
     r"FORM convert_al11_wa.*?REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf\(1\) IN lv_data")
need('an empty line becomes a customer without a name', r"IF lv_blank CO ',\|'\.\s*\n\s*CONTINUE\.")
need('the tax classifications go without country and category (one line, overwritten six times)',
     r'ls_ti-data_key-aland = co_country\.\s*\n\s*ls_ti-data_key-tatyp = lv_tatyp\.')
need('the title text goes into the title key', r'DATA\(lv_title\) = title_key\( is_doc-title \)\.')
need('a new customer has no reconciliation account', r'ls_cc-data-akont\s+= recon\( \)\.')
need('validation leftovers are not discarded before posting',
     r'validate_single\(.*?ENDTRY\.\s*\n\s*discard\( \)\.')
need('SAP\'s customer / supplier buffers are not emptied after a doctor',
     r"CALL METHOD \('CMD_EI_API'\)=>\('INITIALIZE'\)\.")
need('the commit\'s RETURN is not read', r"BAPI_TRANSACTION_COMMIT'\s*\n\s*EXPORTING wait\s+= abap_true\s*\n\s*IMPORTING return = ls_cret\.")
need('a creation is not checked: a partner without its customer (MDS_PPO2) is reported as created',
     r'SELECT SINGLE customer FROM cvi_cust_link WHERE partner_guid = @lv_guid INTO @lv_kunnr\.\s*\n\s*IF lv_kunnr IS INITIAL\.')
need('a new doctor\'s mobile and e-mail are not on the partner\'s address',
     r'APPEND ls_bph TO ls_adr-data-communication-phone-phone\..*?APPEND ls_bpm TO ls_adr-data-communication-smtp-smtp\.')
need('an existing doctor\'s mobile is added again instead of changed by its number',
     r'IF NOT line_exists\( lt_mob\[ tel_number = is_doc-mbl \] \)\.')
need('SAP messages could start the credit update: only F2 170 may be a success message',
     r"DATA\(lv_ty\) = COND bdc_mart\( WHEN is_ret-type CA 'EAX' THEN 'E' ELSE 'W' \)\.")

if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
print('clean - ZSD_MMS_DOC_UPLD reads comma or pipe files and creates / changes doctors as business partners')
