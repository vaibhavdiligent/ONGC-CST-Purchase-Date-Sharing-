"""Cipla's CIMMRA vendor interface posts suppliers as business partners.

ECC: ZFI_CIMMRA_VENDOR_CREATE, ZFI_CIMMRA_EMPVEND and ZFI_CIMMRA_EMPVEND_UPD
called RFCs ZMM_RFC_VENDOR_CREATE / ZMM_RFC_VENDOR_CHANGE, which maintained the
vendor on its own. S/4HANA (November 2026): include ZFI_CIMMRA_BP posts
through CL_MD_BP_MAINTAIN. This keeps it that way:

  - no report calls the ECC RFCs any more, each includes ZFI_CIMMRA_BP and
    starts its processing under START-OF-SELECTION (after a class
    implementation, statements outside an event block are not reached);
  - the include validates, maintains and commits through the BP API and
    reads the commit's verdict;
  - the partner gets its grouping and the supplier roles from the account
    group, and GSTIN / tax number 5 as its own tax numbers - never as LFA1
    fields, where BP does not show them;
  - R_3_USER only ever gets a code SAP accepts (MESSAGE_TYPE_X otherwise).

    python3 tools/cipla/audit_cimmra.py
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
INC = open(os.path.join(ROOT, 'src/zfi_cimmra_bp.prog.abap'), encoding='utf-8').read()
REPORTS = ['zfi_cimmra_vendor_create', 'zfi_cimmra_empvend', 'zfi_cimmra_empvend_upd',
           'zfi_cimmra_vendor_ext', 'zfi_cimmra_vendor_blk']


def code(text):
    return '\n'.join(re.sub(r'".*$', '', l) for l in text.split('\n') if not l.lstrip().startswith('*'))


fail = []
for r in REPORTS:
    src = code(open(os.path.join(ROOT, f'src/{r}.prog.abap'), encoding='utf-8').read())
    if re.search(r"CALL FUNCTION 'ZMM_RFC_VENDOR_(CREATE|CHANGE)'", src, re.I):
        fail.append(f'{r}: still calls the ECC vendor RFC - in S/4HANA the vendor is a business partner')
    if re.search(r"CALL TRANSACTION|\bBDCDATA\b", src, re.I):
        fail.append(f'{r}: still drives a transaction by batch input - XK01/XK02/XK05 are replaced by BP')
    if re.search(r"vmd_ei_api=>maintain", src, re.I):
        fail.append(f'{r}: maintains the vendor through VMD_EI_API, past its business partner')
    if not re.search(r'^INCLUDE zfi_cimmra_bp\.\s*\n\s*\nSTART-OF-SELECTION\.\s*\nPERFORM', src, re.I | re.M):
        fail.append(f'{r}: does not include ZFI_CIMMRA_BP before START-OF-SELECTION and its PERFORMs')
    if not re.search(r'lcl_cimmra_bp=>(create|change|extend|block)\(', src):
        fail.append(f'{r}: never posts through LCL_CIMMRA_BP')

inc = code(INC)
for what, pat in (
        ('validates before posting', r'cl_md_bp_maintain=>validate_single\('),
        ('posts through the BP API', r'cl_md_bp_maintain=>maintain\('),
        ('reads the commit\'s verdict', r"CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'\s*\n\s*EXPORTING wait\s*=\s*abap_true\s*\n\s*IMPORTING return = ls_cret\."),
        ('takes the BP grouping from the account group', r'FROM cvic_vend_to_bp1'),
        ('gives the partner the supplier roles', r'FROM cvic_vend_to_bp2'),
        ('files GSTIN as a partner tax number', r'partner-central_data-taxnumber-taxnumbers'),
        ('keeps STCD3 / STCD5 out of LFA1', r"iv_skip = COND string\(.*\n.*`STCD3,STCD5,KTOKK`\s*\n\s*ELSE `STCD3,STCD5`"),
        ('accepts only R_3_USER codes SAP knows', r"IF lv_r3 CA '123'\.\s*\n\s*ls_tel-contact-data-r_3_user = lv_r3\."),
        ('changes the standard address of an existing partner', r"ls_adr-data_key-operation = 'XXDFLT'"),
        ('extends without copying blocks or deletion flags',
         r"iv_skip = `MANDT,LIFNR,BUKRS,ERDAT,ERNAM,LOEVM,SPERR,NODEL,ZAHLS,`"),
        ('adds the supplier roles an extension needs', r"FROM but100\s*\n\s*WHERE partner = @lv_bp AND rltyp"),
        ('blocks with a blank cell removing the block, as XK05 did',
         r"set\( EXPORTING iv_comp = 'SPERR' iv_value = to_upper\( condense\( CONV string\( iv_sperr \) \) \)")):
    if not re.search(pat, inc, re.I):
        fail.append(f'ZFI_CIMMRA_BP no longer {what}')

# QA 28.11.2026 / 02.12.2026, file CIM_VEND_CRT06112026QA1199: "Enter a valid
# date interval in line EXEMPT" - the CR of the Windows line end stayed in the
# last column (ExemptionTo), the end date was not read, the period had a start
# and no end. The exemption number and period must reach the supplier (BP
# 100170902 takes 1111111111 / 11.11.1900 - 12.11.1900 typed by hand).
_vc = open(os.path.join(ROOT, 'src/zfi_cimmra_vendor_create.prog.abap'), encoding='utf-8').read()
_vcc = code(_vc)
if not re.search(r"ls_with_holding_tax-wt_exnr = condense\( CONV string\( wa_al11-exemptionnumber \) \)\.\s*\n"
                 r"\s*ls_with_holding_tax-wt_exrt = lv_exrt\.\s*\n", _vcc):
    fail.append('ZFI_CIMMRA_VENDOR_CREATE does not send the exemption number and rate whatever the rate - '
                'the file\'s exemption number and period do not reach the supplier')
if not re.search(r"REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf\(1\) IN wa_tab-rec WITH ``\.", _vcc):
    fail.append('ZFI_CIMMRA_VENDOR_CREATE keeps the CR of a Windows line end - the last column (ExemptionTo) '
                'is not read: "Enter a valid date interval in line EXEMPT"')
if "REPLACE ALL OCCURRENCES OF PCRE '[^0-9./\\-]' IN lv WITH ``." not in inc:
    fail.append('ZFI_CIMMRA_BP TO_DATE does not drop what is not a digit or a separator - a date with a CR or '
                'blank around it comes back empty')
if not re.search(r"IF \( lv_exdf IS INITIAL AND lv_exdt IS NOT INITIAL \)\s*\n\s*OR \( lv_exdf IS NOT INITIAL AND lv_exdt IS INITIAL \)", inc):
    fail.append('ZFI_CIMMRA_BP sends an exemption period with one date or the end before the start - SAP refuses '
                'the supplier with "Enter a valid date interval in line EXEMPT" and no word on the values')
# TO_DATE read "20112026" (20.11.2026) as the year 2011: every day from the
# 19th to the 29th without separators.
if 'plausible( lv_from_dmy ) = abap_true THEN lv_from_dmy' not in inc:
    fail.append('ZFI_CIMMRA_BP TO_DATE takes DDMMYYYY of the 19th to the 29th for a year')
if not re.search(r'IF strlen\( lv \) = 8 AND lv CO \'0123456789\' AND plausible\( lv \) = abap_true\.', inc):
    fail.append('ZFI_CIMMRA_BP TO_DATE hands back dates that are not calendar dates')

# 28.11.2026 - what HONC, ZMMS and the employee upload taught, for CIMMRA.
if 'ls_data-vendor-central_data-bankdetail' in inc:
    fail.append('ZFI_CIMMRA_BP sends bank details on the supplier - S/4HANA drops them (CVI_EI 004) '
                'and the vendor is created without its account')
if 'APPEND ls_bk TO ls_data-partner-central_data-bankdetail-bankdetails.' not in inc:
    fail.append('ZFI_CIMMRA_BP does not put the bank details on the business partner')
if not re.search(r'LOOP AT lt_bk_new INTO DATA\(ls_bk_chk\)\.[\s\S]{0,200}FROM lfbk', inc):
    fail.append('ZFI_CIMMRA_BP does not check that a new bank account reached the vendor (LFBK)')
if re.search(r'^\s*ROLLBACK WORK\s*\.', inc, re.M):
    fail.append('ZFI_CIMMRA_BP uses a bare ROLLBACK WORK - the partner buffers stay for the next vendor '
                '(CX_FSBP_PARTNER_INCONSISTENT, HONC)')
if not re.search(r'ENDTRY\.\s*\n\s*discard\( \)\.\s*\n\s*DATA\(lv_bad\) = abap_false\.', inc):
    fail.append('ZFI_CIMMRA_BP does not discard what VALIDATE_SINGLE left before MAINTAIN')
if "CALL METHOD ('VMD_EI_API')=>('INITIALIZE')." not in inc:
    fail.append('ZFI_CIMMRA_BP does not empty the supplier API buffer after a vendor - WY 111 / CVI_API 007 '
                'on every vendor after the first')

# QA 30.11.2026: "No Records Found" with the file in AL11 - the incoming file
# was deleted whatever happened, and nothing said why.
if not re.search(r"IF lv_in_rc = 0 AND lv_ar_rc = 0\.", _vc):
    fail.append('ZFI_CIMMRA_VENDOR_CREATE reads and deletes the incoming file without checking that it '
                'and the archive file opened - the file is lost and "No Records Found" says nothing')
if re.search(r"ENDIF\.\s*\n\s*DELETE DATASET gv_file_inc\.", _vc) and 'ELSE.\n        CLOSE DATASET gv_file_inc.' not in _vc:
    fail.append('ZFI_CIMMRA_VENDOR_CREATE deletes the incoming file outside the success branch')
if 'MESSAGE lv_why1 TYPE' not in _vc:
    fail.append('ZFI_CIMMRA_VENDOR_CREATE says "No Records Found" without the reason')

# QA 30.11.2026: exemption reason ZE on every vendor with a tax code - SAP
# asked for the exemption period and certificate, the BP screen did not.
_wt = re.search(r"IF wa_al11-whttaxcode IS NOT INITIAL AND wa_al11-whttaxtype IS NOT INITIAL\.(.*?)ENDIF\.", _vc, re.S)
if not _wt or "wt_wtexrs" in code(_wt.group(1)):
    fail.append('ZFI_CIMMRA_VENDOR_CREATE sets exemption reason ZE for every vendor with a withholding tax code - '
                'SAP then asks for an exemption period and certificate')
if not re.search(r"IF lv_exrt > 0\.\s*\n\s*ls_with_holding_tax-wt_wtexrs = 'ZE'\.", _vcc):
    fail.append('ZFI_CIMMRA_VENDOR_CREATE no longer gives a real exemption its reason ZE')

# 02.12.2026: every supplier field the file sends is read back after the save -
# COPY drops a field the API has no place for without a word (PAN, MSME
# status, GST class are not in every release's supplier API structure).
for what, pat in (
        ('LFA1 general data', r"differ\( EXPORTING is_src  = is_central-data\s*\n\s*is_sap  = ls_lfa1"),
        ('PAN / GST class / MSME', r"differ\( EXPORTING is_src  = is_cin\s*\n\s*is_sap  = ls_lfa1"),
        ('LFB1 company code data', r"differ\( EXPORTING is_src = <ls_cdat> is_sap = ls_lfb1"),
        ('LFBW withholding tax', r"differ\( EXPORTING is_src = <ls_wtc> is_sap = ls_lfbw"),
        ('LFM1 purchasing data', r"differ\( EXPORTING is_src = <ls_pdat> is_sap = ls_lfm1"),
        ('a response line for what SAP did not take', r"IF lt_diff IS NOT INITIAL\.\s*\n\s*add\( EXPORTING iv_type = 'W'")):
    if not re.search(pat, inc):
        fail.append(f'ZFI_CIMMRA_BP does not read back {what} after the save - a field SAP dropped is reported as created')

# CIMMRA QA, 08.12.2026: bank account with a leading "B", industry key not
# populated, SSI status 0 instead of blank.
if not re.search(r"IF strlen\( lv_acct \) > 1 AND lv_acct\(1\) = 'B'\.\s*\n\s*lv_acct = lv_acct\+1\.\s*\n\s*ENDIF\.\s*\n\s*ls_bank-bankn = lv_acct\.", _vcc):
    fail.append('ZFI_CIMMRA_VENDOR_CREATE sends the bank account number with the leading "B" CIMMRA writes in front of it')
if not re.search(r"ls_cin-j_1issist = wa_al11-msme\.\s*\n\s*IF condense\( CONV string\( wa_al11-msme \) \) = '0'\.\s*\n\s*CLEAR ls_cin-j_1issist\.", _vcc):
    fail.append('ZFI_CIMMRA_VENDOR_CREATE sends SSI status 0 ("No") - it has to be blank in SAP')
for what, pat in (
        ('puts the industry key on the business partner as its industry (S/4HANA derives the supplier\'s key from it)',
         r"ls_is-data_key-keysystem  = lv_istype\.\s*\n\s*ls_is-data_key-ind_sector = lv_sec\..*?"
         r"APPEND ls_is TO ls_data-partner-central_data-industry-industries\."),
        ('says in the response file when the industry key could not be set',
         r"iv_text = \|Industry key \{ lv_ind \} was not set: \|"),
        ('leaves a partner that has an industry alone on a change, and does not send an unchanged key',
         r"IF lv_brsch_now = <lv_brv> OR lv_bp_has_ind = abap_true\.\s*\n\s*CLEAR: <lv_brv>, <lv_brx>\.")):
    if not re.search(pat, inc, re.S):
        fail.append(f'ZFI_CIMMRA_BP no longer {what}')

# Cipla, 11.12.2026: duplicate vendor check on PAN and bank account in every CIMMRA program, and
# the India vendor table of ECC (J_1IMOVEND) named nowhere. The check sits in the include, in POST,
# which CREATE and CHANGE of all the reports go through.
for r in REPORTS + ['zfi_cimmra_bp']:
    if re.search(r'j_1imovend', open(os.path.join(ROOT, f'src/{r}.prog.abap'), encoding='utf-8').read(), re.I):
        fail.append(f'{r.upper()} still names table J_1IMOVEND - in S/4HANA the PAN is LFA1-J_1IPANNO')
_dup = re.search(r'METHOD duplicate\.(.*?)ENDMETHOD\.', inc, re.S)
if not _dup:
    fail.append('ZFI_CIMMRA_BP has no duplicate vendor check (LCL_CIMMRA_BP=>DUPLICATE)')
else:
    _d = _dup.group(1)
    for what, pat in (
            ('does not look for another vendor with the same PAN in LFA1-J_1IPANNO',
             r"SELECT lifnr FROM lfa1\s*\n\s*WHERE j_1ipanno = @lv_pan\s*\n\s*AND lifnr\s*<> @iv_lifnr\s*\n\s*AND loevm\s*= @space"),
            ('reports a PAN duplicate without having found one (SELECT result used outside sy-subrc = 0)',
             r"INTO @lv_pan_of\s*\n\s*UP TO 1 ROWS\.\s*\n\s*ENDSELECT\.\s*\n\s*IF sy-subrc = 0\.\s*\n\s*rv = \|Vendor \{ lv_pan_of ALPHA = OUT \} "
             r"already exists with PAN number"),
            ('refuses a change that leaves the vendor\'s own PAN as it is',
             r"IF iv_change = abap_false OR lv_pan_own <> lv_pan\."),
            ('takes the PAN of the vendor before for the vendor\'s own (LV_PAN_OWN not cleared, miss not handled)',
             r"CLEAR lv_pan_own\.\s*\n\s*IF iv_change = abap_true\.\s*\n\s*SELECT SINGLE j_1ipanno FROM lfa1\s*\n\s*WHERE lifnr = @iv_lifnr "
             r"INTO @lv_pan_own\.\s*\n\s*IF sy-subrc <> 0\.\s*\n\s*CLEAR lv_pan_own\."),
            ('does not look for another vendor with the same bank account in LFBK',
             r"SELECT b~lifnr FROM lfbk AS b\s*\n\s*INNER JOIN lfa1 AS a ON a~lifnr = b~lifnr\s*\n\s*WHERE b~banks\s*= @lv_dbanks\s*\n\s*"
             r"AND b~bankl\s*= @lv_dbankl\s*\n\s*AND b~bankn\s*= @lv_dbankn\s*\n\s*AND b~lifnr <> @iv_lifnr\s*\n\s*AND a~loevm\s*= @space"),
            ('reports a bank duplicate without having found one (SELECT result used outside sy-subrc = 0)',
             r"INTO @lv_bk_of\s*\n\s*UP TO 1 ROWS\.\s*\n\s*ENDSELECT\.\s*\n\s*IF sy-subrc = 0\.\s*\n\s*rv = \|Vendor \{ lv_bk_of ALPHA = OUT \} "
             r"already exists with bank account number"),
            ('carries the bank account of the line before into the next (work fields not cleared per line)',
             r"CLEAR: lv_dbanks, lv_dbankl, lv_dbankn, lv_bk_of\."),
            ('refuses a change for an account the vendor\'s own partner has already',
             r"IF iv_change = abap_true AND iv_bp IS NOT INITIAL\.\s*\n\s*SELECT SINGLE @abap_true FROM but0bk.*?"
             r"IF sy-subrc = 0 AND lv_has = abap_true\.\s*\n\s*CLEAR lv_has\.\s*\n\s*CONTINUE\."),
            ('compares the account without the bank key - the same number at another bank is another account',
             r"lv_dbankl = to_upper\( condense\( comp\( is_any = <ls_dbank> iv_comp = 'BANKL' \) \) \)\.")):
        if not re.search(pat, _d, re.S):
            fail.append(f'LCL_CIMMRA_BP=>DUPLICATE {what}')
_post = re.search(r'METHOD post\.(.*?)ENDMETHOD\.', inc, re.S).group(1)
_call = _post.find('duplicate( iv_change = iv_change')
if _call < 0 or not re.search(r"IF lv_dup IS NOT INITIAL\.\s*\n\s*add\( EXPORTING iv_text = lv_dup\s*\n\s*CHANGING  ct      = et_error \)\.\s*\n\s*RETURN\.", _post):
    fail.append('ZFI_CIMMRA_BP posts a vendor without the duplicate check on PAN and bank account, '
                'or does not hand the refusal to the response file')
elif _call > _post.find('cl_md_bp_maintain=>') > 0 or _call > _post.find('ls_data-partner-header-object_task'):
    fail.append('ZFI_CIMMRA_BP checks for a duplicate vendor only after the vendor is built or posted')


if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
print(f'clean - {len(REPORTS)} CIMMRA reports post through ZFI_CIMMRA_BP and CL_MD_BP_MAINTAIN, '
      f'with grouping, roles and tax numbers on the business partner')
