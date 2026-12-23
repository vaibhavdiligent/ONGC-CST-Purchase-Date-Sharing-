"""Cipla's HONC vendor interface creates and changes suppliers as business partners.

ECC: ZFI_VEND_HONC (includes _DD, _SS, _FD) read the HONC file from AL11 and
created the vendor with an FK01 batch input, changed it with FK02. Both
transactions are gone in S/4HANA. Since November 2026 the program posts
through its own local class LCL_HONC_BP (CL_MD_BP_MAINTAIN), kept apart from
the CIMMRA interface's ZFI_CIMMRA_BP. This keeps
it that way:

  - no batch input is left, ZFI_CIMMRA_BP is not included, and LCL_HONC_BP
    comes before the forms that
    call it (a local class is known only below its definition);
  - create and change go through LCL_CIMMRA_BP, with what FK01 / FK02
    entered: account group Z001, company code 1000, mobile as R_3_USER 3,
    the GST classification sent even when blank (blank = registered), the
    file's bank account replacing the first one on a change;
  - the file layout the program splits is the one HONC sends (the header of
    SMC_Vendor_18112026_120203.csv);
  - a rejected record is found by PAN with a plain READ - TA_DATA1 is not
    sorted by PAN, and a binary search let a rejected new vendor through.

    python3 tools/cipla/audit_honc.py
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))


def read(name):
    return open(os.path.join(ROOT, 'src', name), encoding='utf-8').read()


def code(text):
    return '\n'.join(re.sub(r'".*$', '', l) for l in text.split('\n') if not l.lstrip().startswith('*'))


MAIN = code(read('zfi_vend_honc.prog.abap'))
DD = code(read('zfi_vend_honc_dd.prog.abap'))
FD = code(read('zfi_vend_honc_fd.prog.abap'))
INC = MAIN                     # LCL_HONC_BP lives in the main program

# The HONC file, column by column, and the TY_VENDOR field each goes into.
CSV_HEADER = ('Title|Vendorcode|Vendorname|VendorSearchName|VendorAddress1|VendorAddress2|'
              'VendorAddress3|Postal Code|City|Country|Region|Telephone|Ext1|Telephone2|Ext2|'
              'Mobile Phone|Mobile Phone 2|Fax|Email ID 1|Bank Country|Bank IFSC Code|'
              'Vendor Bank Account No|Account Holder Name|Currency|PAN No|GST|'
              'Vendor Classification|Unique Transaction ID|Flag|Industry Key')
FIELDS = ['title', 'vendor', 'name1', 'sort1', 'street', 'str_suppl1', 'str_suppl2', 'post_code1',
          'city1', 'country', 'region', 'tel_number1', 'tel_extens1', 'tel_number2', 'tel_extens2',
          'mob_number1', 'mob_number2', 'fax_number', 'smtp_addr', 'banks', 'bankl', 'bankn', 'koinh',
          'curren', 'pan', 'gst', 'gstvenclass', 'unique_id', 'flag', 'ind_key']

fail = []

for name, src in (('ZFI_VEND_HONC', MAIN), ('ZFI_VEND_HONC_DD', DD), ('ZFI_VEND_HONC_FD', FD)):
    if re.search(r'CALL TRANSACTION|\bBDCDATA\b|\bBDCMSGCOLL\b|\bbdc_(field|dynpro)1\b', src, re.I):
        fail.append(f'{name}: still drives FK01 / FK02 by batch input - gone in S/4HANA, the '
                    f'vendor is a business partner')
    if re.search(r'vmd_ei_api=>maintain', src, re.I):
        fail.append(f'{name}: maintains the vendor through VMD_EI_API, past its business partner')

if re.search(r'^\s*INCLUDE\s+zfi_cimmra_bp', MAIN + DD + FD, re.I | re.M) or \
   re.search(r'lcl_cimmra_bp', MAIN + DD + FD, re.I):
    fail.append('ZFI_VEND_HONC uses ZFI_CIMMRA_BP - HONC has its own class LCL_HONC_BP, the CIMMRA '
                'include is kept apart')
if not re.search(r'^CLASS lcl_honc_bp IMPLEMENTATION\..*^INCLUDE zfi_vend_honc_fd\.', MAIN, re.I | re.M | re.S):
    fail.append('ZFI_VEND_HONC: LCL_HONC_BP is not defined before INCLUDE ZFI_VEND_HONC_FD - the '
                'forms would not know it')
if not re.search(r'^START-OF-SELECTION\.', MAIN, re.I | re.M):
    fail.append('ZFI_VEND_HONC: no START-OF-SELECTION - after a class implementation the '
                'processing would not be reached')


def form(src, name):
    m = re.search(rf'^FORM {name}\b.*?^ENDFORM\.', src, re.I | re.M | re.S)
    return m.group(0) if m else ''


create, change, bp_data = form(FD, 'create_vendor'), form(FD, 'change_vendor'), form(FD, 'bp_data')
if 'lcl_honc_bp=>create(' not in create:
    fail.append('CREATE_VENDOR does not create the vendor through LCL_HONC_BP=>CREATE')
if 'lcl_honc_bp=>change(' not in change:
    fail.append('CHANGE_VENDOR does not change the vendor through LCL_HONC_BP=>CHANGE')
if not re.search(r'iv_bank_replace\s*=\s*abap_true', change):
    fail.append('CHANGE_VENDOR adds the file\'s bank account next to the old one - FK02 replaced '
                'the first account')
if not re.search(r'iv_comm_replace\s*=\s*abap_true', change):
    fail.append('CHANGE_VENDOR adds the file\'s mobile and e-mail next to the old ones - FK02 '
                'overwrote the standard ones')
if re.search(r'vendor-central_data-bankdetail', INC, re.I):
    fail.append('LCL_HONC_BP sends bank details on the supplier - in S/4HANA CVI takes them from '
                'the business partner (CVI_EI004)')
if not re.search(r'iv_keep_blank\s*=\s*`VEN_CLASS`', change):
    fail.append('CHANGE_VENDOR does not send a blank GST classification - a vendor that registers '
                'for GST would stay "not registered"')
if not re.search(r'iv_industry\s*=\s*wa_data-ind_key', create) or \
   not re.search(r'iv_industry\s*=\s*wa_data-ind_key', change):
    fail.append('the industry key of the file is not passed on create and change')
for what, pat in (('account group Z001', r"cs_central-data-ktokk = 'Z001'\."),
                  ('company code 1000', r"cs_comp-data_key-bukrs = '1000'\."),
                  ('the mobile as R_3_USER 3', r"telephone = is_data-mob_number1 r_3_user = '3'"),
                  ('the reconciliation account of ZFI_VEND_G', r'cs_comp-data-akont\s*= gv_akont\.'),
                  ('withholding tax type and code', r'witht\s*= gv_witht\s*\n\s*wt_withcd = gv_withcd'),
                  ('the PAN', r'cs_cin-j_1ipanno = is_data-pan\.'),
                  ('the GSTIN', r'cs_central-data-stcd3 = is_data-gst\.')):
    if not re.search(pat, bp_data):
        fail.append(f'BP_DATA no longer gives the vendor {what}, as FK01 did')

m = re.search(r'SPLIT wa_records-rec AT \'\|\' INTO(.*?)\.', FD, re.S)
split = re.findall(r'wa_data-(\w+)', m.group(1)) if m else []
if split != FIELDS:
    fail.append(f'GET_FILE_DATA splits the HONC file into {split} - the file is {CSV_HEADER}')
if len(CSV_HEADER.split('|')) != len(FIELDS):
    fail.append('the audit\'s own HONC layout is inconsistent')

if not re.search(r"IF wa_data-flag <> 'A' AND wa_data-flag <> 'U'\.", FD):
    fail.append('VALIDATE_DATA skips a row whose flag is neither A nor U without a word - the run then '
                'only mails an empty list')
if not re.search(r"IF ta_data_tmp IS INITIAL\..*no mail sent.*ELSE\.\s*\n\s*PERFORM send_det_mail\.", MAIN, re.S):
    fail.append('ZFI_VEND_HONC mails the users even for a file without vendor rows, and logs nothing')
if re.search(r'READ TABLE ta_data1 INTO wa_data1 WITH KEY pan = wa_data-pan BINARY SEARCH', FD, re.I):
    fail.append('VALIDATE_DATA looks up rejected records by PAN with BINARY SEARCH on TA_DATA1, '
                'which is sorted by bank key - rejected new vendors slip through and are created')

for what, pat in (
        ('places the industry key by T016 and TB038A',
         r'FROM t016 WHERE brsch = @lv_brsch.*FROM tb038a WHERE ind_sector = @lv_sec'),
        ('sends the fields asked for even when blank', r'ASSIGN COMPONENT lv_kf OF STRUCTURE is_cin'),
        ('overwrites the first bank details ID in place on request, as FK02 typed over line 1 - an '
         'insert plus delete left both accounts on the partner',
         r'ls_bk-task\s*= c_update\.\s*\n\s*ls_bk-data_key = lt_bk_old\[ 1 \]-bkvid\.'),
        ('sends bank details on the business partner, where CVI takes them from',
         r'APPEND ls_bk TO ls_data-partner-central_data-bankdetail-bankdetails\.'),
        ('overwrites the standard telephone / fax / e-mail by its CONSNUMBER on request',
         r'ls_tel-contact-data-consnumber = ls_o2-consnumber\..*ls_fax-contact-data-consnumber = '
         r'ls_o3-consnumber\..*ls_smt-contact-data-consnumber = ls_o6-consnumber\.'),
        ('leaves the name of a person partner alone', r"IF lv_bptype = '1'\."),
        ('sends on a change only supplier fields that differ from LFA1 - any supplier field makes CVI '
         're-derive the industry (CVI_MAPPING 002 "Industry 92")',
         r"SELECT SINGLE \* FROM lfa1 WHERE lifnr = @lv_lifnr INTO @DATA\(ls_lfa1_now\)\..*"
         r"get_included_view\( \).*IF <lv_vx> = abap_true AND <lv_vd> = <lv_vo>\.\s*\n\s*CLEAR: <lv_vd>, <lv_vx>\."),
        ('saves a change in two steps - bank, address, tax first, the supplier fields on their own after '
         'it - so a CVI_MAPPING 002 refusal loses only those',
         r"ls_vc_later = ls_data-vendor-central_data-central\.\s*\n\s*ENDIF\.\s*\n\s*CLEAR ls_data-vendor-central_data-central\..*"
         r"ls_data2-vendor-central_data-central\s*= ls_vc_later\..*save\( EXPORTING is_data\s*= ls_data2"),
        ('keeps the supplier header in the first step of a change - without it SAP ran the partner-to-'
         'supplier synchronisation at COMMIT WORK, where an error is a short dump',
         r"CLEAR ls_data-vendor-central_data-central\.\s*\n\s*ENDIF\.\s*\n\s*\n\s*DATA\(lv_saved\) = save\( EXPORTING is_data\s*= ls_data\s*\n"),
        ('posts a change with the file\'s industry as the partner\'s standard one when SAP refuses the partner '
         'only for its standard industry having no vendor industry key (CVI_MAPPING 002, "Industry 92")',
         r"ls_isx-data_key-ind_sector = lv_oldstd\.\s*\n\s*ls_isx-data-ind_default\s*= abap_false\..*"
         r"ls_isx-data_key-ind_sector = lv_fsec\.\s*\n\s*ls_isx-data-ind_default\s*= abap_true\..*"
         r"save\( EXPORTING is_data\s*= ls_alt"),
        ('validates every save before posting - an error found only at COMMIT WORK is a short dump '
         '(CX_FSBP_PARTNER_INCONSISTENT, CRS, 20.11.2026)',
         r"METHOD save\..*?cl_md_bp_maintain=>validate_single\(.*?cl_md_bp_maintain=>maintain\("),
        ('discards what the validation left (BAPI_TRANSACTION_ROLLBACK and buffer reset) before posting',
         r"ENDTRY\.\s*\n(?:\s*\n)*\s*discard\( \)\..*METHOD discard\.\s*\n(?:\s*\n)*\s*CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'\."),
        ('reads the partner\'s numbers and e-mails without restricting to an empty person number - a person\'s '
         'mobile was not seen and inserted again (AM 605)',
         r"FROM adr2\s*\n\s*WHERE addrnumber = @lv_bpadr\s*\n\s*ORDER BY"),
        ('sends nothing for a bank account the partner already has',
         r"OR to_upper\( lv_koinh_in \) = to_upper\( condense\( CONV string\( ls_bk_same-koinh \) \) \)\.\s*\n\s*CONTINUE\."),
        ('shows the partner\'s bank details, industries and CVI assignment, or telephone numbers when SAP '
         'refuses a change with R1 228, CVI_MAPPING 002 or AM 605',
         r"diagnose\( EXPORTING iv_bp\s*= lv_bp.*METHOD diagnose\.|METHOD diagnose\..*diagnose\( EXPORTING iv_bp\s*= lv_bp"),
        ('leaves the industry alone on a change when the partner has any (BUT0IS) - the supplier\'s key '
         'is derived from the partner\'s standard industry and cannot be set through the supplier '
         '(KBA 3581473, CVI_MAPPING 002)',
         r'FROM but0is\s*\n\s*WHERE partner = @lv_bp INTO @lv_bp_has_ind\.\s*\n'
         r'\s*IF lv_bp_has_ind = abap_true\.\s*\n\s*CLEAR lv_ind\.'),
        ('never sends BRSCH on a change', r"IF lv_t016 = abap_true AND iv_change = abap_false\."),
        ('picks the standard industry system (TB038) when several hold the file\'s industry - the industry '
         'was silently not set',
         r"ELSEIF lines\( lt_istype \) > 1\.\s*\n\s*DATA\(lv_stdsys\) = std_system\( \)\..*METHOD std_system\.|"
         r"METHOD std_system\..*ELSEIF lines\( lt_istype \) > 1\.\s*\n\s*DATA\(lv_stdsys\) = std_system\( \)\."),
        ('ignores industries filed under a blank industry system (TB038A) - 0009 counted as in two systems '
         'and was not set',
         r"INTO TABLE @DATA\(lt_istype\)\..*?DELETE lt_istype WHERE istype IS INITIAL\."),
        ('says in the log when a partner without an industry gets none', r"Industry \{ lv_ind \} not set on business partner"),

        ('leaves out an unchanged industry key on a change - CVI would insert the mapped industry '
         'again (CVI_MAPPING 002 "Industry 92 ... could not be assigned")',
         r'SELECT SINGLE brsch FROM lfa1 WHERE lifnr = @lv_lifnr INTO @lv_brsch_now\.\s*\n\s*'
         r'IF lv_brsch_now = <lv_brv>\.\s*\n\s*CLEAR: <lv_brv>, <lv_brx>\.'),
        ('keys an address change by the address GUID (BUT020) - without it BP refuses the change '
         'with R11 130 "An address with GUID ... does not exist"',
         r'SELECT SINGLE address_guid FROM but020.*ls_adr-data_key-guid = lv_aguid\.'),
        ('passes the telephone extension', r'ls_tel-contact-data-extension = lv_ext\.'),
        ('saves the row without a new telephone number SAP refuses with AM 605 - bank account, e-mail and '
         'address were lost with it (vendor 100070780, 09.12.2026)',
         r"IF lv_only_tel = abap_true\..*"
         r"DELETE ls_adr3-data-communication-phone-phone WHERE contact-task = c_insert\..*"
         r"lv_saved = save\( EXPORTING is_data\s*= ls_notel"),
        ('tries without the telephone number only when AM 605 is all SAP has against the change',
         r"IF NOT \( \( ls_e3-id = 'AM' AND ls_e3-number = '605' \)\s*\n\s*OR ls_e3-message CS 'Assignment of usage' \)\.\s*\n"
         r"\s*lv_only_tel = abap_false\."),
        ('sends a new mobile number SAP refuses as the default one (AM 605) again without the default flag, '
         'before it gives the number up (defect 764, vendor 100042724, 16.12.2026)',
         r"IF <ls_ph4>-contact-data-r_3_user = '3'\.\s*\n\s*<ls_ph4>-contact-data-r_3_user = '2'\.\s*\n"
         r"\s*APPEND CONV string\( <ls_ph4>-contact-data-telephone \) TO lt_mob\..*"
         r"IF lt_mob IS NOT INITIAL\.\s*\n\s*IF save\( EXPORTING is_data\s*= ls_plain"),
        ('posts without the number only after SAP refused it without the default flag too',
         r"IF save\( EXPORTING is_data\s*= ls_plain.*?ENDIF\.\s*\n\s*ENDIF\.\s*\n(?:\s*\n)*\s*IF lv_saved = abap_false\.\s*\n"
         r"\s*CLEAR et_error\.\s*\n\s*lv_saved = save\( EXPORTING is_data\s*= ls_notel"),
        ('makes the mobile number it added the default one where SAP has not (DEFAULT_MOBILE): BP shows the '
         'default mobile number only',
         r"default_mobile\( EXPORTING is_data\s*= ls_data.*METHOD default_mobile\.|"
         r"METHOD default_mobile\..*default_mobile\( EXPORTING is_data\s*= ls_data"),
        ('changes the default flag of the entry SAP stored, by its number, through a validated save',
         r"METHOD default_mobile\.(?:(?!ENDMETHOD).)*ls_tel-contact-task\s*= c_update\.\s*\n"
         r"\s*ls_tel-contact-data-consnumber = lv_cons\.\s*\n\s*ls_tel-contact-data-r_3_user\s*= '3'\.\s*\n"
         r"\s*ls_tel-contact-datax-r_3_user\s*= abap_true\.(?:(?!ENDMETHOD).)*save\( EXPORTING is_data\s*= ls_prom"),
        ('reads the entry again after making it the default mobile number - a save SAP accepts is not yet '
         'a flag SAP has set',
         r"METHOD default_mobile\.(?:(?!ENDMETHOD).)*DATA\(lv_done\) = save\( EXPORTING is_data\s*= ls_prom(?:(?!ENDMETHOD).)*"
         r"SELECT SINGLE r3_user FROM adr2\s*\n\s*WHERE addrnumber = @iv_adrnr AND consnumber = @lv_cons AND tel_number = @lv_num"
         r"(?:(?!ENDMETHOD).)*IF lv_done = abap_true AND lv_r3now = '3'\."),
        ('says what SAP had against the number without the default flag',
         r"LOOP AT lt_err_pl INTO DATA\(ls_pl\)\.(?:(?!ENDLOOP).)*Without the default flag SAP said: \{ ls_pl-message \}(?:(?!ENDLOOP).)*TO lt_note\."),
        ('leaves the default flag alone when the address has a default mobile number or the new number '
         'stands there more than once',
         r"METHOD default_mobile\.(?:(?!ENDMETHOD).)*IF lv_rows > 1\.(?:(?!ENDIF).)*RETURN\.(?:(?!ENDMETHOD).)*"
         r"IF lv_hasdf = abap_true\.(?:(?!ENDIF).)*RETURN\."),
        ('says in the log when the number was added but not as the default mobile number',
         r"METHOD default_mobile\.(?:(?!ENDMETHOD).)*ELSE\.(?:(?!ENDMETHOD).)*added, NOT as default mobile - set it in BP"),
        ('starts the log of a number that was not added with a short line - ZFI_HONC_VEND-MESSAGE cut the '
         'reason off (defect 764)',
         r"message = \|Number \{ lv_dropped \} NOT added: SAP refused it at the \{ lv_tel_stage \} - \| &&\s*\n"
         r"\s*\|enter it in BP\| \)\s*\n\s*TO lt_note\.\s*\n\s*APPEND VALUE bapiret2\(\s*\n\s*type\s*= 'W'\s*\n"
         r"\s*message = \|Telephone number \{ lv_dropped \} NOT added"),
        ('shows what the address holds when a number was not added',
         r"gv_stage = lv_tel_stage\.\s*\n\s*diagnose\( EXPORTING iv_bp\s*= lv_bp(?:(?!ENDLOOP).)*"
         r"LOOP AT lt_diag INTO DATA\(ls_dg\) FROM lv_ndiag\.\s*\n\s*ls_dg-type = 'W'\.\s*\n\s*APPEND ls_dg TO lt_note\."),
        ('names in the log the telephone number that was not added',
         r"Telephone number \{ lv_dropped \} NOT added to business partner.*TO lt_note\."),
        ('keeps the telephone refusal in the log of a row that could not be saved without the number either',
         r"IF lv_saved = abap_false\.\s*\n(?:\s*\n)*\s*INSERT LINES OF lt_err_tel INTO et_error INDEX 1\."),
        ('empties SAP\'s address memory with the partner\'s buffers (ADDR_MEMORY_CLEAR) - a number the '
         'validation put there must not be met again by the posting (AM 605)',
         r"METHOD discard\.(?:(?!ENDMETHOD).)*CALL FUNCTION 'ADDR_MEMORY_CLEAR'\s*\n\s*EXPORTING\s+force\s*= abap_true"),
        ('says in the log when the address memory could not be emptied, and at which step SAP refused',
         r"IF sy-subrc <> 0\.\s*\n\s*gv_addr_kept = abap_true\..*refused at the \{ gv_stage \}.*"
         r"CLEAR: et_error, et_success, gv_stage, gv_addr_kept\.")):
    if not re.search(pat, INC, re.I | re.S):
        fail.append(f'LCL_HONC_BP no longer {what}')

if re.search(r'CLEAR ls_data-vendor\.', INC) or re.search(r'iv_validate', INC):
    fail.append('LCL_HONC_BP posts a change without validation or without the supplier header - SAP then '
                'finds the partner\'s error at COMMIT WORK and the run ends in a short dump (CRS, 20.11.2026)')
if len(re.findall(r'MODIFY zfi_honc_vend FROM TABLE ta_honc\.\s*\n\s*COMMIT WORK\.', FD)) != 3:
    fail.append('ZFI_HONC_VEND is not committed with each vendor - the rollback of the next vendor\'s '
                'posting loses the log entry')

n_save = len(re.findall(r'save\( EXPORTING is_data\s*= ls_data\s*\n', INC))
if n_save != 1:
    fail.append(f'LCL_HONC_BP saves the same request {n_save} times - after a failed save the partner\'s '
                f'buffers still hold it, and a second save writes the bank details twice (CRS, 20.11.2026)')

if re.search(r"task\s*= c_delete", INC):
    fail.append('LCL_HONC_BP deletes a bank detail - with time-dependent bank details the old one stays '
                'and the partner shows two accounts (CRS, 20.11.2026); overwrite line 1 instead')

# ---- 23.12.2026, PAN DRZPP8574F: "Grouping Z001 has external number assignment. Please enter a valid number."
# BP grouping Z001 was set to take its numbers from outside; the partner was created without a number, as FK01
# created the vendor. Where the grouping wants a number, the program chooses it.
nn = re.search(r'METHOD next_number\.(.*?)\n\s*ENDMETHOD\.', MAIN, re.S)
NN = nn.group(1) if nn else ''
if not NN:
    fail.append('LCL_HONC_BP has no NEXT_NUMBER - a new vendor of a BP grouping with external numbers is refused '
                '("Grouping Z001 has external number assignment")')


def nneed(what, pat, text=None):
    if not re.search(pat, NN if text is None else text, re.S):
        fail.append(what)


nneed('a new vendor is created without asking whether its BP grouping wants a number',
      r"IF iv_change = abap_false\.(?:(?!ENDIF\.\s*\n\s*ls_data-partner-header-object_task).)*"
      r"next_number\( EXPORTING iv_ktokk\s*= is_central-data-ktokk\s*\n\s*iv_given\s*= lv_lifnr", MAIN)
nneed('a grouping that wants a number and gets none is posted all the same - SAP refuses it without saying why',
      r"IF lv_need = abap_true AND lv_newno IS INITIAL\.\s*\n\s*add\( EXPORTING iv_text = \|No number for the new "
      r"vendor: \{ lv_nowhy \}\|\s*\n\s*CHANGING\s+ct\s+= et_error \)\.\s*\n\s*RETURN\.", MAIN)
nneed('the number the program chose is not said in the log', r"Number \{ lv_newno ALPHA = OUT \} was chosen by the "
      r"program", MAIN)
nneed('the number of the record before is used again (LV_NEED / LV_NEWNO / LV_NOWHY not cleared)',
      r"CLEAR: lv_need, lv_newno, lv_nowhy\.", MAIN)
nneed('a grouping that gives the number itself gets one from the program',
      r"IF lv_bext = abap_false\.\s*\n\s*RETURN\.\s*\n\s*ENDIF\.\s*\n\s*ev_needed = abap_true\.")
nneed('the number range of the grouping is read without its failure being said',
      r"TRY\.\s*\n\s*SELECT SINGLE \('NRRNG'\) FROM tb001 WHERE bu_group = @lv_grp INTO @lv_nr\.\s*\n\s*"
      r"IF sy-subrc <> 0\.\s*\n\s*ev_why = .*?RETURN\..*?CATCH cx_sy_open_sql_error "
      r"INTO DATA\(lx_nr\)\.\s*\n\s*ev_why = ")
nneed('a number is chosen although the vendor account group assigns its own - partner and vendor would differ',
      r"IF lv_vext = abap_false\.\s*\n\s*ev_why = .*?RETURN\.")
nneed('the next number is not counted on from the highest vendor of the account group',
      r"SELECT MAX\( lifnr \) FROM lfa1\s*\n\s*WHERE ktokk = @iv_ktokk AND lifnr BETWEEN @lv_lo AND @lv_hi\s*\n\s*"
      r"INTO @lv_max\.")
nneed('a highest vendor number that is not a number is counted on from',
      r"ELSEIF lv_max CN '0123456789'\.\s*\n\s*ev_why = .*?RETURN\.")
nneed('a number a vendor or a business partner holds already is taken',
      r"SELECT SINGLE @abap_true FROM lfa1 WHERE lifnr = @lv_cand INTO @lv_there\.\s*\n\s*IF sy-subrc <> 0\.\s*\n"
      r"\s*CLEAR lv_there\.\s*\n\s*SELECT SINGLE @abap_true FROM but000 WHERE partner = @lv_cand INTO @lv_there\."
      r"\s*\n\s*IF sy-subrc <> 0\.\s*\n\s*ev_lifnr = lv_cand\.")
nneed('a number beyond the interval of the vendor number range is taken',
      r"IF lv_cand > lv_hi\.\s*\n\s*EXIT\.")
nneed('no free number is not said', r"IF ev_lifnr IS INITIAL\.\s*\n\s*ev_why = .*?RETURN\.")
nneed('a number outside the interval of the BP grouping is handed back',
      r"IF ev_lifnr < lv_blo OR ev_lifnr > lv_bhi\.\s*\n\s*ev_why = .*?CLEAR ev_lifnr\.")
# ---- the number the file brings (23.12.2026: "the file which is coming will have vendor no - can't we assign
# the same to the BP")
nneed('the vendor number of the file is not handed to the creation - the new vendor gets another number', 
      r"IF wa_data-vendor IS NOT INITIAL\.\s*\n\s*lv_given = \|\{ wa_data-vendor ALPHA = IN \}\|\.\s*\n\s*ENDIF\.\s*\n"
      r"\s*lcl_honc_bp=>create\(\s*\n\s*EXPORTING iv_lifnr\s*= lv_given", FD)
nneed('the number of the vendor before is handed to the next creation (LV_GIVEN not cleared)',
      r"DATA lv_given TYPE lfa1-lifnr\.\s*\n\s*CLEAR lv_given\.", FD)
nneed('a number of the file that a vendor holds already is taken for the new vendor',
      r"IF iv_given IS NOT INITIAL\.\s*\n\s*CLEAR lv_there\.\s*\n\s*SELECT SINGLE @abap_true FROM lfa1 WHERE lifnr = "
      r"@iv_given INTO @lv_there\.\s*\n\s*IF sy-subrc = 0\.\s*\n\s*ev_why = .*?RETURN\.")
nneed('a number of the file that a business partner holds already is taken for the new vendor',
      r"SELECT SINGLE @abap_true FROM but000 WHERE partner = @iv_given INTO @lv_there\.\s*\n\s*IF sy-subrc = 0\.\s*\n"
      r"\s*ev_why = .*?RETURN\.")
nneed('a number of the file outside the interval of the vendor number range is taken',
      r"IF iv_given CO '0123456789' AND \( iv_given < lv_lo OR iv_given > lv_hi \)\.\s*\n\s*ev_why = .*?RETURN\.")
nneed('the program counts a number although the file brings one',
      r"ev_lifnr = iv_given\.\s*\n\s*ENDIF\.\s*\n\s*IF ev_lifnr IS INITIAL\.\s*\n\s*SELECT MAX\( lifnr \) FROM lfa1")
nneed('a number of the file is handed to SAP although the BP grouping assigns its own numbers',
      r"IF lv_lifnr IS NOT INITIAL\.\s*\n\s*APPEND VALUE bapiret2\(\s*\n\s*type\s*= 'W'\s*\n\s*message = \|Number "
      r"\{ lv_lifnr ALPHA = OUT \} of the file is NOT used.*?CLEAR lv_lifnr\.", MAIN)
nneed('the log does not say whether the number is the file\'s or the program\'s',
      r"WHEN lv_lifnr IS NOT INITIAL\s*\n\s*THEN \|Number \{ lv_newno ALPHA = OUT \} of the file is used", MAIN)
if re.search(r'\b(INSERT|UPDATE|MODIFY)\s+(nriv|tb001|t077k)\b', NN, re.I):
    fail.append('NEXT_NUMBER writes a number range table')

if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
print('clean - ZFI_VEND_HONC creates and changes HONC vendors as business partners through '
      'their own LCL_HONC_BP, with the FK01 / FK02 data and the HONC file layout')
