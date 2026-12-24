"""The CCBJI customer and supplier programs keep what Cipla's go-live taught.

Both programs are generated from tools/ccej/bp_maint/*.abap. In November 2026
the same kind of upload went live at Cipla, and each of these faults reached
production there before it was found. This audit reads the CCBJI source for
the shape of each fix, so the two programs cannot fall back:

  - bank details belong to the business partner (BUT0BK, by bank details ID);
    sent on the customer / supplier they are ignored - CVI_EI 004 "Bank data
    is provided from the business partner";
  - a new record's telephone, mobile, fax and e-mail go on the partner's
    address, or they are dropped;
  - tax numbers go to the business partner under their category, where the
    country has one;
  - what the validation leaves in the partner's buffers is discarded before
    posting, through BAPI_TRANSACTION_ROLLBACK (a bare ROLLBACK WORK does not
    refresh them) - else a later COMMIT dumps with CX_FSBP_PARTNER_INCONSISTENT;
  - a creation is checked afterwards: with postprocessing active SAP saves the
    partner and parks the customer / supplier error in MDS_PPO2.

    python3 tools/ccej/audit_bp_lessons.py
"""
import glob, os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
RAW = '\n'.join(open(f, encoding='utf-8').read()
                for f in sorted(glob.glob(os.path.join(ROOT, 'tools/ccej/bp_maint/*.abap'))))
SRC = '\n'.join(re.sub(r'(?<![`|\'])\s"\s.*$', '', l) for l in RAW.split('\n')
                if not l.lstrip().startswith('*') and not l.lstrip().startswith('"'))

fail = []


def need(what, pat, flags=re.S):
    if not re.search(pat, SRC, flags):
        fail.append(what)


if re.search(r"WHEN 'BANK'\. lv_path = `CENTRAL_DATA-BANKDETAIL-BANKDETAILS`", SRC):
    pass  # LINE_OF still knows the path; what matters is that BUILD never takes it for BANK
need('bank details are not put on the business partner (PARTNER-CENTRAL_DATA-BANKDETAIL) - on the '
     'customer / supplier CVI ignores them',
     r"METHOD bank_line\..*?`PARTNER-CENTRAL_DATA-BANKDETAIL-BANKDETAILS`.*?ENDMETHOD\.")
need('a bank entry of the file still goes through LINE_OF (the customer / supplier side) in BUILD',
     r"IF ls_e-grp = 'BANK'\..*?CONTINUE\.\s*\n\s*ENDIF\.\s*\n\s*DATA\(lr_l\) = line_of\(")
need('a changed bank field is not written to the partner\'s bank line',
     r"WHEN 'BANK'\.\s*\n.*?bank_line\( ir_ext = lr_ext is_ent = ls_bke \)")
need('a new account does not get the next free bank details ID of the partner',
     r"lv_bkvid = \|\{ mv_bknext WIDTH = 4 ALIGN = RIGHT PAD = '0' \}\|\.")
need('bank details that are no longer valid are counted as the partner\'s accounts',
     r"METHOD bp_banks\..*?bk_valid_to\s+< lv_now.*?CONTINUE\.")
need('a new record\'s telephone / mobile is not put on the business partner\'s address',
     r"APPEND ls_nph TO ls_adr-data-communication-phone-phone\.")
need('a new record\'s e-mail is not put on the business partner\'s address',
     r"APPEND ls_nsm TO ls_adr-data-communication-smtp-smtp\.")
need('tax numbers are written into KNA1 / LFA1 only - they belong to the business partner where the '
     'country has the category',
     r"APPEND ls_tn TO es_ext-partner-central_data-taxnumber-taxnumbers\.")
need('a tax number without a category in the system is lost instead of staying on the customer / supplier',
     r"IF lv_tcat IS INITIAL\.\s*\n\s*set_field\( ir_line = lr_cd is_chg = ls_tx-chg \)\.")
need('what the validation left in the buffers is not discarded before posting',
     r"ENDTRY\.\s*\n\s*discard\( \)\.\s*\n\s*LOOP AT lt_map")
need('DISCARD does not roll back through BAPI_TRANSACTION_ROLLBACK',
     r"METHOD discard\.\s*\n\s*CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'\.")
if re.search(r'^\s*ROLLBACK WORK\.', SRC, re.M):
    fail.append('a bare ROLLBACK WORK is left - it does not refresh the business partner\'s buffers; use DISCARD')
need('a creation is not checked afterwards - a partner saved without its customer / supplier (MDS_PPO2) '
     'would be reported as created',
     r"IF is_obj-exists = abap_false\.\s*\n.*?num_by_guid\( lv_ng \) IS INITIAL.*?MDS_PPO2")

# Reviewed field by field, 27.11.2026.
need('the catalogue takes no fields for a part whose structure name gives none - it falls back to the '
     'structure the upload writes to', r"IF lt_c IS INITIAL\.\s*\n(?:\s*\".*\n)*\s*lt_c = path_comps\( is_g-grp \)\.")
need('the partner\'s own name, search terms and title are not sent - BP keeps the old ones after a change',
     r"LOOP AT is_obj-chg INTO DATA\(ls_nb\) WHERE grp = 'ADDR'\..*?`SEARCHTERM1`.*?`TITLE_KEY`")
need('organisation names are sent to a partner that is a person',
     r"DATA\(lv_isorg\) = xsdbool\( lv_create = abap_true OR lcl_cfg=>bp_is_org\( lv_bp0 \) = abap_true \)\.")
need('a new mobile is made the standard number next to an existing landline - two standard numbers',
     r"IF ls_cm-kind = `MOB`\.\s*\n\s*IF line_exists\( lt_com\[ kind = `TEL` del = abap_false \] \)\.")
need('a company code added to an existing record does not get the FI role (FLCU00 / FLVN00)',
     r"line_exists\( is_obj-ent\[ grp = 'COMP' task = gc_ins \] \).*?THEN 'FLCU00' ELSE 'FLVN00'")
need('a number given in the file is not passed as the partner number for an external grouping',
     r"lcl_cfg=>bp_ext\(.*?es_ext-partner-header-object_instance-bpartner = is_obj-num\.")
need('BVTYP of the file is not used as the bank details ID of a new account',
     r"IF ls_bv-fld-api = 'BVTYP'\..*?bank_line\( ir_ext = lr_ext is_ent = ls_e iv_bkvid = lv_bvask \)")

# Custom fields (appends on KNA1, KNVV, LFA1, LFB1 ...): offered only with a place in the
# API structure AND a change flag; otherwise the column is refused with the reason.
need('a custom field without a change flag (DATAX) is offered - SAP would ignore its value',
     r"IF lt_apix IS NOT INITIAL AND NOT line_exists\( lt_apix\[ table_line = CONV string\( ls_d-fieldname \) \] \)\.")
need('a column for a table field that is not in the API is refused without saying why',
     r"READ TABLE mt_why INTO DATA\(ls_why\) WITH TABLE KEY name = lv_h\.")

# ---- carried over on 01.12.2026: what the last week of Cipla's go-live added
need('SAP\'s supplier / customer API buffer is not emptied after a record - WY 111 "Supplier ##1 does not match '
     'interval of number range" and CVI_API 007 on every new record after the first',
     r"METHOD reset_bp\..*?CALL METHOD \('CMD_EI_API'\)=>\('INITIALIZE'\)\..*?"
     r"CALL METHOD \('VMD_EI_API'\)=>\('INITIALIZE'\)\..*?ENDMETHOD\.")
need('the record is not read again after the save - a value SAP dropped or parked (MDS_PPO2) is reported as changed',
     r"IF lv_posted = abap_true AND p_test = abap_false\.\s*\n\s*addr_direct\([^.]*\.\s*\n\s*dsd_direct\([^.]*\.\s*\n\s*ukm_direct\([^.]*\.\s*\n\s*cpn_direct\([^.]*\.\s*\n\s*isj_direct\([^.]*\.\s*\n\s*lt_bad = verify\( is_obj = ls_o iv_num = lv_saved \)\.")
need('a value SAP did not take is still logged as "Changed"',
     r"WHEN lv_posted = abap_false OR lv_nottaken = abap_true THEN 'W'")
need('an added entry (bank account, partner function ...) that is not there after the save is logged as added',
     r"lv_entbad = abap_true\s*\n\s*THEN \|Entry NOT added")
need('the check after the save does not look at the entries the file adds or deletes',
     r"METHOD verify\..*?LOOP AT is_obj-ent INTO DATA\(ls_e\) WHERE task = gc_ins OR task = gc_del\..*?ENDMETHOD\.")
need('warnings of the API are swallowed - they are what explains a record that went half way',
     r"ELSEIF ls_r2-type = 'W'\.\s*\n(?:\s*\".*\n)*\s*sap_msg\(")
need('CVI_MAPPING 002 ("Industry ... could not be assigned") is shown without what it means',
     r"WHEN is_ret-id = 'CVI_MAPPING' AND is_ret-number = '002'")
need('a new bank account is not checked against the bank master before posting',
     r"IF lv_g = 'BANK' AND lv_task = gc_ins\..*?lcl_cfg=>bank_exists\(")
need('the industry key is sent on the customer / supplier only - SAP derives it from the partner\'s standard industry',
     r"ls_ins-data-ind_default\s+= abap_true\.\s*\n\s*ls_ins-datax-ind_default\s+= abap_true\.\s*\n\s*"
     r"APPEND ls_ins TO es_ext-partner-central_data-industry-industries\.")
need('the partner\'s old standard industry keeps the flag next to the new one',
     r"ls_ins-data-ind_default\s+= abap_false\.\s*\n\s*ls_ins-datax-ind_default\s+= abap_true\.")
need('on a change that switches the standard industry the key is sent as well - CVI assigns the industry twice',
     r"IF lv_create = abap_true OR ls_itgt-ind_sector IS INITIAL\.\s*\n\s*set_field\( ir_line = lr_cd is_chg = ls_brs \)\.")
need('industry assignments filed under no industry system are taken',
     r"IF <lv_t> IS INITIAL OR <lv_s> IS INITIAL OR <lv_b> IS INITIAL\.\s*\n\s*CONTINUE\.")
need('a company code / sales area / entry that changes nothing is sent as an empty update line',
     r"IF ls_e-task = gc_upd AND NOT line_exists\( is_obj-chg\[ grp = ls_e-grp key = ls_e-key \] \)\.\s*\n\s*CONTINUE\.")
need('a code Excel shortened (8 for 0008) is not read as the system has it before it is compared',
     r"DATA\(lv_nrm\)\s+= lcl_chk=>norm\( is_f = ls_f iv_val = lv_asis \)\.")
need('a key Excel shortened (1 for 01) is taken as it stands - it names a sales area or bank that does not exist',
     r"METHOD row_key\..*?ls_kv-val = lcl_chk=>norm\( is_f = ls_kv-fld iv_val = ls_kv-val it_ctx = lt_ctx \)\..*?ENDMETHOD\.")
need('NORM changes a value that is known as it stands',
     r"METHOD norm\..*?IF lv_refused = abap_false\s*\n\s*AND known\( is_f = is_f iv_val = iv_val it_ctx = it_ctx \) <> space\.\s*\n\s*RETURN\.")
# ---- a code without its zeros where the dictionary names no check table (CCBJI, T11, 10.12.2026)
need('a value CHECK could not check is taken for known - instruction key 1 (LFA1-DTAWS has no check table in the '
     'dictionary) went to SAP as it stood: "Instruction key 1 does not exist" [F2 147]',
     r"DATA\(lv_refused\) = xsdbool\( check\( is_f = is_f iv_val = iv_val it_ctx = it_ctx \) IS NOT INITIAL \)\.")
need('a field without a check table is not looked up in the value table of its domain (DD01L-ENTITYTAB)',
     r"METHOD vt\..*?SELECT SINGLE entitytab FROM dd01l\s*\n\s*WHERE domname = @iv_dom AND as4local = 'A' INTO @lv_et\..*?"
     r"METHOD known\..*?vt\( EXPORTING iv_dom = is_f-domname IMPORTING ev_tab = lv_tab ev_col = lv_col \)\.")
need('a filled-up value is taken where SAP does not have it',
     r"OR \( lv_refused = abap_false AND known\( is_f = is_f iv_val = lv_pad it_ctx = it_ctx \) = 'X' \)\.")
need('NORM no longer reads codes without a check table (the early return for them is back)',
     r"METHOD norm\.\s*\n\s*rv = iv_val\.\s*\n\s*IF is_f-inttype <> 'C' OR is_f-convexit IS NOT INITIAL OR is_f-leng < 2\s*\n"
     r"\s*OR iv_val IS INITIAL OR iv_val CN '0123456789' OR strlen\( iv_val \) >= is_f-leng\.\s*\n\s*RETURN\.")
need('the country, region and language of the address are not handed to the checks of the general data - for a '
     'new record a check table keyed by country cannot be read',
     r"VALUE string_table\( \( `LAND1=COUNTRY` \) \( `REGIO=REGION` \) \( `SPRAS=LANGU` \) \)\..*?"
     r"INSERT VALUE #\( fld = CONV fieldname\( lv_gen \) val = lv_av \) INTO TABLE lt_ctx\.")
need('NORM takes a filled-up value although several exist',
     r"IF lv_hits = 1\.\s*\n\s*rv = lv_hit\.\s*\n\s*ENDIF\.\s*\n\s*ENDMETHOD\.")
need('an account of the record that differs from the file\'s only by leading zeros is added as a second account',
     r"IF iv_grp = 'BANK' AND iv_num IS NOT INITIAL AND mo_db IS BOUND")
need('a person partner\'s telephone / e-mail is not seen (read under "no person" only) - the file\'s number is '
     'added again at every upload (AM 605)',
     r"LOOP AT lt_adr6 INTO DATA\(ls_6\) WHERE addrnumber = ls_an-cadr AND persnumber = ls_an-pers\.")
need('a person partner\'s telephone / fax / e-mail is looked for on the customer\'s / supplier\'s own address - '
     'it hangs on the partner\'s standard address (the one a change is sent to): empty cells in the download',
     r"IF <ls_anp>-pers IS NOT INITIAL\.\s*\n\s*DATA\(lv_sadr\) = lcl_cfg=>std_addr_no\(.*?<ls_anp>-cadr = lv_sadr\.")
if re.search(r"LOOP AT lt_adr[236] INTO [^.]*WHERE addrnumber = ls_an-adrnr", SRC):
    fail.append('telephone / fax / e-mail are read on the address number of the customer / supplier, not on the '
                'address the numbers hang on (LS_AN-CADR)')
# ---- an address value the business partner has no field for (11.12.2026)
need('an address field the business partner\'s address has no place for is offered - ADRC-EXTENSION1 was posted, '
     'dropped by SAP and reported only after the save ("NOT taken over")',
     r"DATA\(lt_bc\) = comps\( 'BAPIBUS1006_ADDRESS' \)\..*?"
     r"IF lt_bpa IS NOT INITIAL AND own_of_bp\( CONV string\( ls_m-api \) \) = abap_false\s*\n"
     r"\s*AND NOT line_exists\( lt_bpa\[ table_line = CONV string\( ls_m-api \) \] \)\.\s*\n"
     r"\s*IF line_exists\( lt_bas\[ table_line = CONV string\( ls_m-adrc \) \] \)\.\s*\n\s*ls_af-bas = abap_true\.\s*\n\s*ELSE\.\s*\n"
     r"\s*INSERT VALUE #\( name = \|ADRC-\{ ls_m-adrc \}\|")
# ---- ADRC-EXTENSION1 / -EXTENSION2: the LSMW object BIG_XK01_VENGEN filled them (11.12.2026)
need('an address field the LSMW filled and the business partner interface has no place for is not written - '
     'ADRC-EXTENSION1 / -EXTENSION2 go through SAP\'s address services after the save',
     r"METHOD addr_direct\..*?CALL FUNCTION 'ADDR_GET'.*?MOVE-CORRESPONDING ls_val TO ls_dat\..*?CALL FUNCTION 'ADDR_UPDATE'.*?"
     r"CALL FUNCTION 'ADDR_MEMORY_SAVE'.*?CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'")
need('ADDR_UPDATE is given the address without reading it first - every field it is not given is emptied',
     r"CALL FUNCTION 'ADDR_GET'(?:(?!CALL FUNCTION 'ADDR_UPDATE').)*MOVE-CORRESPONDING ls_val TO ls_dat\.")
need('a value the address services did not write is not said',
     r"IF lv_why IS NOT INITIAL\..*?discard\( \)\..*?CALL FUNCTION 'ADDR_MEMORY_CLEAR'.*?DATA\(lv_say\) = \|NOT written - \{ lv_why \}"
     r".*?LOOP AT lt_bas INTO ls_bc\.\s*\n\s*mo_log->add\([^.]*?iv_msg = lv_say \)\.")
need('a failure on the business partner\'s address is reported as "NOT written" although the record\'s own address holds '
     'the value - or a failure on the record\'s own address is played down to an information',
     r"DATA\(lv_only_bp\) = xsdbool\( lv_own IS NOT INITIAL AND lv_adr IS NOT INITIAL AND lv_adr <> lv_own \)\.\s*\n"
     r"\s*DATA\(lv_say\) = \|NOT written[^\n]*\n\s*IF lv_only_bp = abap_true\.\s*\n\s*lv_say = \|Written to the address of the record"
     r".*?iv_type = COND #\( WHEN lv_only_bp = abap_true THEN 'I' ELSE 'W' \)")
# ---- CCBJI, M4R, 15./16.12.2026: EXTENSION1 "NOT taken over", no reason given - on three new suppliers
# and on the change of two existing ones. A customer / supplier and its business partner each have an
# address number of their own (KNA1 / LFA1-ADRNR and BUT020). The value went to the partner's address
# alone: saved there without an error, while the supplier's own address - the one XK02 and the LSMW
# wrote, every program reads and VERIFY looks at - stayed as it was.
need('an address field written through the address services does not go to the record\'s own address '
     '(KNA1 / LFA1-ADRNR) - it is saved on the business partner\'s address alone and the customer / supplier '
     'keeps its old value',
     r"METHOD addr_direct\..*?DATA\(lv_own\) = lcl_cfg=>own_addr_no\( CONV [\w@]+\( iv_num \) \)\.\s*\n"
     r"\s*DATA\(lv_bpa\) = lcl_cfg=>std_addr_no\( CONV [\w@]+\( iv_num \) \)\.\s*\n"
     r"\s*IF lv_own IS NOT INITIAL\.\s*\n\s*APPEND lv_own TO lt_adr\.\s*\n\s*ENDIF\.\s*\n"
     r"\s*IF lv_bpa IS NOT INITIAL AND lv_bpa <> lv_own\.\s*\n\s*APPEND lv_bpa TO lt_adr\.\s*\n\s*ENDIF\.")
need('a record without an address of its own is written on its partner\'s address and reported as done',
     r"IF lv_own IS INITIAL\.\s*\n\s*lv_why = `the record has no address of its own[^\n]*\n\s*CLEAR lt_adr\.")
need('the addresses of a record are not each written, read again and reported - one of them is left out',
     r"LOOP AT lt_adr INTO lv_adr\.(?:(?!ENDLOOP\.\s*\n\s*\n\s*IF lv_why IS NOT INITIAL).)*ls_sel-addrnumber = lv_adr\."
     r"(?:(?!ENDMETHOD).)*lv_miss = addr_missing\( iv_adr = lv_adr it_bas = lt_bas \)\.(?:(?!ENDMETHOD).)*"
     r"IF lv_why IS NOT INITIAL\.\s*\n\s*EXIT\.\s*\n\s*ENDIF\.\s*\n\s*ENDLOOP\.")
need('the list of addresses of one record is not emptied for the next record',
     r"DATA lt_adr TYPE STANDARD TABLE OF ad_addrnum WITH EMPTY KEY\.\s*\n\s*DATA lv_adr TYPE ad_addrnum\.\s*\n\s*CLEAR: lt_adr, lv_adr\.")
need('OWN_ADDR_NO does not read the address number of the customer / supplier itself, or uses a miss',
     r"METHOD own_addr_no\.\s*\n\s*CLEAR rv\.\s*\n\s*IF gc_side = 'C'\.\s*\n\s*SELECT SINGLE adrnr FROM kna1 WHERE kunnr = @iv_num INTO @rv\.\s*\n"
     r"\s*ELSE\.\s*\n\s*SELECT SINGLE adrnr FROM lfa1 WHERE lifnr = @iv_num INTO @rv\.\s*\n\s*ENDIF\.\s*\n"
     r"\s*IF sy-subrc <> 0\.\s*\n\s*CLEAR rv\.")
# ---- the same days: "no error" of the address services is not yet a value in ADRC
need('the address services work on what an earlier save left in their memory - the memory is not emptied before '
     'the address is read (ADDR_MEMORY_CLEAR before ADDR_GET, in every attempt)',
     r"METHOD addr_direct\..*?DO 2 TIMES\.(?:(?!CALL FUNCTION 'ADDR_GET').)*CALL FUNCTION 'ADDR_MEMORY_CLEAR'\s*\n\s*EXPORTING\s*\n"
     r"\s*force\s*=\s*abap_true(?:(?!CALL FUNCTION 'ADDR_GET').)*IF lv_why IS INITIAL\.(?:(?!ENDIF\.).)*CALL FUNCTION 'ADDR_GET'")
need('"no error" of the address services is taken for "written" - the address is not read again from the database '
     'after the save, and a value that is not there is not tried a second time',
     r"METHOD addr_direct\..*?DO 2 TIMES\..*?CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'.*?ENDTRY\.\s*\n\s*IF lv_why IS NOT INITIAL\.\s*\n"
     r"\s*EXIT\.\s*\n\s*ENDIF\.\s*\n\s*lv_miss = addr_missing\( iv_adr = lv_adr it_bas = lt_bas \)\.\s*\n"
     r"\s*IF lv_miss IS INITIAL\.\s*\n\s*EXIT\.\s*\n\s*ENDIF\.\s*\n\s*ENDDO\.")
need('a value the address services lost without an error is not said with what they returned',
     r"IF lv_why IS INITIAL AND lv_miss IS NOT INITIAL\.\s*\n\s*lv_why = \|SAP's address services reported no error, but address "
     r"\{ lv_adr \} does not hold the value: \{ lv_miss \}.*?\{ lv_try \}.*?\{ lv_chg \}.*?\{ lv_rc \}")
need('the attempts of one address carry over into each other - what one attempt filled is not cleared for the next',
     r"DO 2 TIMES\.\s*\n\s*lv_try = sy-index\.\s*\n\s*CLEAR: ls_sel, ls_val, ls_dat, lt_err, lv_rc, lv_chg, lv_miss, lv_why\.")
need('ADDR_UPDATE does not say whether it saw a change (DATA_HAS_CHANGED not taken)',
     r"CALL FUNCTION 'ADDR_UPDATE'(?:(?!CALL FUNCTION).)*IMPORTING\s*\n\s*returncode\s*=\s*lv_rc\s*\n\s*data_has_changed\s*=\s*lv_chg")
need('ADDR_MISSING does not read the address of today from the database (ADRC, standard version)',
     r"METHOD addr_missing\.(?:(?!ENDMETHOD).)*FROM adrc\s*\n\s*WHERE addrnumber = @iv_adr AND nation = @space\s*\n"
     r"\s*AND date_from <= @sy-datum AND date_to >= @sy-datum(?:(?!ENDMETHOD).)*IF sy-subrc <> 0 OR lt_now IS INITIAL\.\s*\n"
     r"\s*rv = `a row valid today \(table ADRC\)`\.\s*\n\s*RETURN\.")
need('ADDR_MISSING does not compare the fields the address services were given',
     r"METHOD addr_missing\.(?:(?!ENDMETHOD).)*LOOP AT it_bas INTO DATA\(ls_b\)\.(?:(?!ENDMETHOD).)*"
     r"IF to_upper\( \|\{ <lv_db> \}\| \) <> to_upper\( \|\{ <lv_nw> \}\| \)\.\s*\n\s*rv = COND")
need('the address of a record stays in the memory of the address services for the record that follows',
     r"iv_msg = lv_say \)\.\s*\n\s*ENDLOOP\.\s*\n\s*ELSE\.\s*\n\s*TRY\.\s*\n\s*CALL FUNCTION 'ADDR_MEMORY_CLEAR'"
     r"(?:(?!ENDTRY).)*IF sy-subrc <> 0\.\s*\n\s*lcl_note=>add\((?:(?!ENDTRY).)*CATCH cx_sy_dyn_call_illegal_func INTO DATA\(lx_mc2\)\.\s*\n"
     r"\s*lcl_note=>add\(")
need('such a field is placed in the request to the business partner interface as well',
     r"WHEN 'ADDR'\.\s*\n\s*IF ls_c-fld-bas = abap_true\.\s*\n\s*CONTINUE\.")
need('a change of nothing but such fields is sent to the business partner interface as an empty change',
     r"IF only_bas\( ls_o \) = abap_true\.\s*\n\s*lv_posted = abap_true\.\s*\n\s*ELSE\.\s*\n\s*lv_posted = post\(")
if len(re.findall(r"CALL FUNCTION 'ADDR_UPDATE'", SRC)) != 1 or re.search(r"\b(UPDATE|MODIFY|INSERT)\s+adrc\b", SRC, re.I):
    fail.append('the address is written outside ADDR_DIRECT, or by a statement on ADRC - the address services are '
                'the one way past the business partner interface, for the fields it has no place for')
need('COPY_LIKE drops a filled value the target has no place for without handing it back',
     r"METHOD copy_like\..*?ASSIGN COMPONENT ls_cmp-name OF STRUCTURE cs_tox TO <lv_tx>\.\s*\n\s*IF sy-subrc <> 0\.\s*\n"
     r"\s*APPEND CONV string\( ls_cmp-name \) TO et_lost\..*?ASSIGN COMPONENT ls_cmp-name OF STRUCTURE cs_to TO <lv_t>\.\s*\n"
     r"\s*IF sy-subrc <> 0\.\s*\n\s*APPEND CONV string\( ls_cmp-name \) TO et_lost\.")
if len(re.findall(r"lcl_util=>copy_like\(", SRC)) != len(re.findall(r"IMPORTING et_lost\s*= lt_lost2?\s*\n", SRC)) \
   or len(re.findall(r"no_place\( is_obj = is_obj it_lost = lt_lost2? \)\.", SRC)) != len(re.findall(r"lcl_util=>copy_like\(", SRC)):
    fail.append('an address is copied to the business partner without asking what could not be placed (ET_LOST) '
                'and refusing the record for it (NO_PLACE)')
need('a value with no place on the partner\'s address does not stop the record',
     r"METHOD no_place\..*?skip\( is_chg = ls_lc")
need('the address number is offered as a field of the file (LFA1-ADRNR / KNA1-ADRNR) - SAP assigns it',
     r"IF is_g-grp = 'CENT' AND ls_d-fieldname = 'ADRNR'\.\s*\n\s*INSERT VALUE #\( name = ls_f-name")
need('"Address is provided from the business partner" [CVI_EI 012] is listed on every row as a warning to act on',
     r"IF is_ret-id = 'CVI_EI' AND is_ret-number = '012' AND is_ret-type = 'W'\.\s*\n\s*RETURN\.")
# ---- Incoterms location and required indicators (10.12.2026)
need('the Incoterms location of an ECC / LSMW file (INCO2) is not sent as "Incoterms location 1" (INCO2_L) - '
     'S/4HANA reads only that field: "Enter incoterm location 1" [V2 860]',
     r"IF ls_i2-fld-fld <> 'INCO2'\.\s*\n\s*CONTINUE\.\s*\n\s*ENDIF\.\s*\n\s*DATA\(ls_il\) = lcl_cat=>by_name\( \|\{ ls_i2-fld-tab \}-INCO2_L\| \)\..*?"
     r"add_chg\( EXPORTING is_chg = VALUE #\( row = ls_i2-row grp = ls_i2-grp key = ls_i2-key fld = ls_il new = lr_il")
need('INCO2 overwrites an Incoterms location 1 the file gives itself',
     r"OR line_exists\( cs_obj-chg\[ grp = ls_i2-grp key = ls_i2-key fld-name = ls_il-name \] \)\.\s*\n\s*CONTINUE\.")
need('"is a required entry field" (CVI_API 003) and "Enter incoterm location 1" (V2 860) come without what to do',
     r"WHEN is_ret-id = 'CVI_API' AND is_ret-number = '003'.*?WHEN is_ret-id = 'V2' AND is_ret-number = '860'")
# ---- a template for new records may hold every field (10.12.2026)
need('the template for new records refuses fields of several repeating parts - a supplier / customer with one '
     'bank account and one partner function could not be created from one file (CCBJI, 10.12.2026)',
     r"DATA\(lv_free\) = xsdbool\( p_crt = abap_true AND s_num\[\] IS INITIAL AND s_bp\[\] IS INITIAL \)\.\s*\n"
     r"\s*lcl_sel=>complete\( EXPORTING it_names\s*= lcl_sel=>names\( \)\s*\n\s*iv_create\s*= p_crt\s*\n\s*iv_free\s*= lv_free")
# ---- a sample for new records (Create, with numbers) with several repeating parts (11.12.2026, Q4R)
need('a sample for new records with fields of several repeating parts is refused - "Fields of one repeating part '
     'per file only" (CCBJI, Q4R, variant TEST1_CREAT_DO, 11.12.2026)',
     r"IF lv_err IS NOT INITIAL AND lv_free = abap_false\.\s*\n\s*CLEAR: lt_fld, lv_act, lv_err, lt_unk\.\s*\n"
     r"\s*lcl_sel=>complete\( EXPORTING it_names\s*= lcl_sel=>names\( \)\s*\n\s*iv_create\s*= p_crt\s*\n\s*iv_free\s*= abap_true"
     r".*?lv_first = xsdbool\( lv_err IS INITIAL AND p_crt = abap_true \)\.")
# ---- a download of existing records (Change) with several repeating parts (16.12.2026, M4R)
need('a download of existing records with fields of several repeating parts is refused - "Fields of one repeating '
     'part per file only" (CCBJI, M4R, 16.12.2026: all 549 fields; 11 fields with bank details and partner functions)',
     r"lv_first = xsdbool\( lv_err IS INITIAL AND p_crt = abap_true \)\.\s*\n\s*lv_stack = xsdbool\( lv_err IS INITIAL AND p_crt = abap_false \)\.")
need('such a download is laid out by one of its repeating parts - the entries of the other parts are lost or doubled',
     r"IF lv_stack = abap_true\.\s*\n(\s*\".*\n)*\s*CLEAR lv_rep\.")
need('such a download does not give every entry of every repeating part a row of its own',
     r"IF lv_stack = abap_true\.\s*\n(\s*\".*\n)*\s*LOOP AT lt_rg INTO DATA\(lv_rg\)\.(?:(?!ENDMETHOD).)*?"
     r"LOOP AT lo_db->records\( iv_grp = lv_rg iv_num = lv_n \) INTO DATA\(ls_se\)\.(?:(?!ENDMETHOD).)*?rgrp = lv_rg\s*\n\s*rkey = ls_se-key \) TO lt_slot\.")
need('a row of one entry carries the key of a company code / organisation the entry does not hang on',
     r"ckey = COND #\( WHEN lv_rpar = 'COMP' THEN lv_spk \)\s*\n\s*skey = COND #\( WHEN lv_rpar = 'SALE' OR lv_rpar = 'PURC' THEN lv_spk \)")
need('a row of one entry shows the cells of another repeating part - read back, its entry is taken twice',
     r"CLEAR lr_v\.\s*\n\s*IF NOT \( lv_stack = abap_true AND lcl_cat=>grp\( ls_f-grp \)-rep = abap_true\s*\n"
     r"\s*AND ls_f-grp <> ls_slot-rgrp \)\.\s*\n\s*lr_v = lo_db->value\(")
need('a company code / organisation without an entry gets no row in such a download although the file has its fields',
     r"IF lv_cgrp IS NOT INITIAL AND lv_cdata = abap_true\.(?:(?!ENDMETHOD).)*?APPEND VALUE #\( ckey = ls_sc-key \) TO lt_slot\."
     r"(?:(?!ENDMETHOD).)*?IF lv_sgrp IS NOT INITIAL AND lv_sdata = abap_true\.(?:(?!ENDMETHOD).)*?APPEND VALUE #\( skey = ls_ss-key \) TO lt_slot\.")
need('a download with one row per entry does not say so',
     r"WHEN lv_stack = abap_true\s*\n\s*THEN ` - one row per entry")
# ---- CCBJI, 16.12.2026: the "data line" fields are taken out of both programs
need('a field CCBJI took out of the programs is offered again (ADRC-EXTENSION1 / -EXTENSION2, LFA1 / KNA1-DATLT, -TELTX)',
     r"METHOD add\.(?:(?!ENDMETHOD).)*IF retired\( is_f-name \) = abap_true\.\s*\n\s*INSERT VALUE #\( name = is_f-name(?:(?!ENDMETHOD).)*"
     r"INTO TABLE mt_why\.\s*\n\s*RETURN\.")
need('the list of fields taken out of the programs is not complete',
     r"METHOD retired\.(?:(?!ENDMETHOD).)*`ADRC-EXTENSION1`(?:(?!ENDMETHOD).)*`ADRC-EXTENSION2`(?:(?!ENDMETHOD).)*`LFA1-DATLT`"
     r"(?:(?!ENDMETHOD).)*`LFA1-TELTX`(?:(?!ENDMETHOD).)*`KNA1-DATLT`(?:(?!ENDMETHOD).)*`KNA1-TELTX`")
need('a saved choice still holds a field taken out of the programs - the download says "chosen field(s) are not known"',
     r"METHOD chosen\.(?:(?!ENDMETHOD).)*IF lcl_cat=>retired\( condense\( CONV string\( ls_s-low \) \) \) = abap_true\.\s*\n\s*CONTINUE\.")
need('a sample with several repeating parts is laid out by one of them - the other parts\' cells take that part\'s key',
     r"IF lv_first = abap_true\.\s*\n(\s*\".*\n)*\s*CLEAR lv_rep\.")
need('a sample with several repeating parts does not show the first entry of each part',
     r"WHEN lcl_cat=>grp\( ls_f-grp \)-rep = abap_true AND lv_first = abap_true\s*\n\s*THEN first_entry\( io_db   = lo_db")
need('the first entry of a part is taken from another company code / organisation than the row\'s',
     r"IF lv_pn > 0 AND prefix\( iv_key = ls_e-key iv_n = lv_pn \) <> lv_pkey\.\s*\n\s*CONTINUE\.")
need('a part the record has no entry of shows the cells of another entry (no "no entry" key)',
     r"METHOD first_entry\.\s*\n\s*rv = gc_noentry\.")
need('a sample that shows only the first entry of each repeating part does not say so',
     r"WHEN lv_first = abap_true\s*\n\s*THEN ` - sample: the first entry of each repeating part`")
need('a file with several repeating parts gets an ACTION column - the upload refuses such a file',
     r"ev_action = xsdbool\( lines\( lt_rep \) = 1 \)\.")
if not re.search(r"IF lines\( lt_rep \) > 1 AND iv_free = abap_false\.", SRC):
    fail.append('a download of existing records no longer keeps to one repeating part per file - two bank accounts '
                'and five partner functions of one record do not fit side by side')
# ---- the download shows what the tables hold, for every field (09.12.2026)
need('a column of the download whose field is not found takes the field of the column before it',
     r"CLEAR ls_f\.\s*\n\s*READ TABLE lt_all INTO ls_f WITH KEY name = lv_n\.\s*\n\s*IF sy-subrc <> 0\.\s*\n\s*CONTINUE\.")
need('the partner\'s standard address is read without its period - BUT021_FS is kept by time (VALID_FROM / VALID_TO, '
     'time stamps), and a partner whose standard address was changed may be answered with last year\'s',
     r"METHOD std_addr_bp\..*?GET TIME STAMP FIELD lv_now\.\s*\n\s*SELECT addrnumber FROM but021_fs\s*\n"
     r"\s*WHERE partner = @iv_bp AND adr_kind = 'XXDEFAULT'\s*\n\s*AND valid_from <= @lv_now AND valid_to >= @lv_now")
if re.search(r"SELECT SINGLE addrnumber FROM but021_fs", SRC):
    fail.append('BUT021_FS is read with SELECT SINGLE - which period\'s standard address comes back is left to chance; '
                'use LCL_CFG=>STD_ADDR_BP')
need('an amount a save did not take is shown as stored, not as the file has it',
     r"lv_now = lcl_val=>amount_ext\( is_f = ls_c-fld iv_val = <lv_cur>")
need('what could not be read, checked or reset (LCL_NOTE) is not shown in the result list',
     r"LOOP AT lcl_note=>take\( \) INTO DATA\(lv_note1\)\.\s*\n\s*mo_log->add\(.*"
     r"LOOP AT lcl_note=>take\( \) INTO DATA\(lv_note2\)\.\s*\n\s*mo_log->add\(")
need('an amount is written to the file as it is stored - 10,000 JPY stands in the table as 100.00, so every yen '
     'amount was a hundredth in the download',
     r"lv_cell = lcl_val=>amount_ext\( is_f\s*= ls_f\s*\n\s*iv_val\s*= <lv_v>\s*\n\s*iv_waers = lo_db->currency\(")
need('an amount of the file is sent to SAP as it stands - a yen amount of an LSMW file is posted a hundredfold',
     r"lv_waers = row_currency\(.*?DATA\(lv_fac\) = lcl_val=>cur_factor\( is_f = ls_f iv_waers = lv_waers \)\..*?"
     r"<lv_new> = lv_amt / lv_fac\.")
need('an amount with more decimal places than its currency has is rounded without a word',
     r"IF lv_back \* lv_fac <> lv_amt\.\s*\n\s*mo_log->add\(")
need('the currency of an amount is not taken from the field\'s own reference (DFIES-REFTABLE / REFFIELD)',
     r"IF is_d-datatype = 'CURR'\.\s*\n\s*rs-curtab = is_d-reftable\.\s*\n\s*rs-curfld = is_d-reffield\.")
need('the decimal places of a currency are not read from TCURX (2 when it is not listed)',
     r"ls_cd-dec\s*= 2\.\s*\n\s*SELECT SINGLE currdec FROM tcurx WHERE currkey = @lv_w INTO @DATA\(lv_cd\)\.\s*\n\s*IF sy-subrc = 0\.")
need('a company code / purchasing organisation / sales area without an entry of the repeating part gets no row - '
     'its own fields are empty or missing in the download although the table has them',
     r"IF lv_pgrp IS NOT INITIAL AND lv_pdata = abap_true\.\s*\n\s*LOOP AT lo_db->records\( iv_grp = lv_pgrp iv_num = lv_n \)")
if re.search(r"FROM adr[236] FOR ALL ENTRIES IN @lt_nr\s*\n\s*WHERE addrnumber = @lt_nr-table_line AND persnumber = @space", SRC):
    fail.append('telephone / fax / e-mail are read for "no person" only - a person partner\'s are not seen')
need('eight digits that are no date year-first are refused instead of read day-first (31122026)',
     r"lv_dmy = \|\{ lv\+4\(4\) \}\{ lv\+2\(2\) \}\{ lv\(2\) \}\|\.")
need('a withholding tax exemption period that ends before it starts is left to SAP ("Enter a valid date interval '
     'in line EXEMPT")',
     r"IF lv_wfrom IS NOT INITIAL AND lv_wto IS NOT INITIAL AND lv_wfrom > lv_wto\.")

need('a code Excel shortened whose check table has a second key (region 1 of JP for 01) is refused',
     r"DATA\(lv_fix\) = lcl_chk=>norm\( is_f = ls_c-fld iv_val = lv_val it_ctx = lt_ctx \)\.")
need('a shortened code that is what SAP has already is sent as a change',
     r"IF <lv_same> = <lv_v>\.\s*\n\s*DELETE cs_obj-chg INDEX lv_cix\.")

# ---- every problem is said where the user can act on it (01.12.2026)
need('a value that finds no place in SAP\'s interface is dropped in silence - the list still says "Changed"',
     r"METHOD set_field\..*?IF lr_d IS NOT BOUND\.\s*\n\s*skip\(.*?IF lr_x IS NOT BOUND\.\s*\n\s*skip\(.*?"
     r"CATCH cx_sy_conversion_error\.\s*\n\s*skip\(.*?ENDMETHOD\.")
need('a record with a value that cannot be sent is posted without it',
     r"IF mt_skip IS NOT INITIAL\..*?NOT POSTED.*?CONTINUE\.\s*\n\s*ENDIF\.\s*\n\s*IF only_bas\( ls_o \) = abap_true\.")
need('a value whose row names no company code / sales area / entry goes nowhere without a word',
     r"IF lt_kneed IS NOT INITIAL AND lv_rawc IS NOT INITIAL\s*\n\s*AND \( lv_key CO '\|' OR own_blank\( iv_grp = ls_f-grp "
     r"iv_key = lv_key \) = abap_true \)\.\s*\n\s*mo_log->add\(")
need('a message of SAP is not shown under the file\'s own column and row',
     r"METHOD sap_msg\..*?LOOP AT is_obj-chg INTO DATA\(ls_c\) WHERE fld-api = lv_api\..*?"
     r"iv_row = ls_hit-row.*?iv_field = ls_hit-fld-name.*?ENDMETHOD\.")
need('a message of SAP is shown without its message class and number',
     r"\| \[\{ is_ret-id \} \{ is_ret-number \}\]\|")
need('a record with errors is passed over without a line that says it was not posted',
     r"IF ls_o-err = abap_true\.\s*\n(?:\s*\".*\n)*\s*mo_log->add\([^.]*NOT POSTED")
need('a record SAP refused has no line that says nothing of it was changed',
     r"IF lv_posted = abap_false\.\s*\n\s*mo_log->add\([^.]*NOT POSTED - SAP refused")
need('an unexpected error in one record ends the whole run instead of that record',
     r"CATCH cx_root INTO DATA\(lx_rec\)\.\s*\n\s*discard\( \)\.")

# ---- the business partner's own data (BUT000, BUT0ID, BUT100), added 03.12.2026
need('a field name on its own is looked for in the partner\'s tables first - COUNTRY, a field of the address '
     'until then, becomes ambiguous and files that worked are refused',
     r"LOOP AT mt_fld INTO DATA\(ls_f\) WHERE fld = lv_h AND qual = abap_false\.\s*\n\s*IF is_bp\( ls_f-grp \) = abap_true\.\s*\n\s*CONTINUE\.")
need('the country of a telephone number takes the name COUNTRY from the address - files that worked are refused',
     r"ls_cf-qual = abap_true\.\s*\n\s*add\( ls_cf \)\.")
need('the partner\'s own parts are read by customer / supplier number - they are keyed by the partner',
     r"WHEN 'BPGN' OR 'BPID' OR 'BPRL'\.\s*\n\s*load_bp\( is_g = ls_g it_num = it_num \)\.")
need('the partner\'s parts are not filed under the customer / supplier the partner is linked to',
     r"METHOD load_bp\..*?cvi_cust_link.*?cvi_vend_link.*?`PARTNER IN @LT_PACK`.*?iv_num = CONV string\( ls_np-num \).*?ENDMETHOD\.")
# CCBJI, 09.12.2026 - recheck of everything that can fail without a word
need('a change of address, telephone, fax or e-mail is sent on the customer / supplier alone - SAP takes the '
     'address from the business partner (ZFI_VEND_HONC; ZSD_MMS_SF_UPLD "not updated in BP")',
     r"IF lv_create = abap_false\..*?ls_pa-task\s+= gc_upd\.\s*\n\s*ls_pa-data_key-operation = gc_stdadr\.\s*\n\s*"
     r"ls_pa-data_key-guid\s+= lv_aguid\..*?APPEND ls_pa TO es_ext-partner-central_data-address-addresses\.")
need('telephone, fax and e-mail of a change are sent on the partner AND on the customer / supplier - a new number '
     'could be added twice',
     r"MOVE-CORRESPONDING <ls_cc> TO ls_pa-data-communication EXPANDING NESTED TABLES\.\s*\n\s*CLEAR <ls_cc>\.")
need('the key of the partner\'s standard address is not the address GUID of BUT020',
     r"METHOD std_addr_guid\.(?:(?!ENDMETHOD).)*?FROM but020(?:(?!ENDMETHOD).)*?std_addr_bp\( lv_bp \)"
     r"(?:(?!ENDMETHOD).)*?SELECT SINGLE address_guid FROM but020")
need('the operation that names the standard address is not XXDFLT', r"gc_stdadr TYPE c LENGTH 6 VALUE 'XXDFLT'")
if re.search(r"CATCH cx_sy_dyn_call_error\.\s*\n\s*<lv> = lv_c\.", SRC):
    fail.append('a conversion exit that cannot be called leaves the value unconverted without a word '
                '(EN as language key E, SP as a partner function SAP does not have)')
need('a conversion exit that cannot be called is not said',
     r"CATCH cx_sy_dyn_call_error INTO DATA\(lx_cv\)\.\s*\n\s*ev_err = ")
need('a number longer than its field is cut off by ALPHA without a word - the row names another record',
     r"IF is_f-convexit = 'ALPHA' AND is_f-leng > 0 AND strlen\( lv_c \) > is_f-leng\.\s*\n\s*ev_err = ")
need('"Records at most" 0 or below is accepted: 0 reads everything and writes nothing, a negative number dumps',
     r"IF p_max < 1\.\s*\n\s*MESSAGE 'Records at most must be 1 or more'\(032\) TYPE 'E'\.")
need('company code / organization given alone: the file comes back with headings only and nothing said',
     r"IF \( s_bukrs\[\] IS NOT INITIAL OR s_org\[\] IS NOT INITIAL \)\s*\n\s*AND s_num\[\] IS INITIAL AND s_bp\[\] IS INITIAL\.\s*\n\s*MESSAGE")
need('a chosen field the program does not know (variant of an earlier version) is left out of the file in silence',
     r"APPEND lv_n TO et_unknown\..*?IF lt_unk IS NOT INITIAL\.")
need('a selection that finds no record is reported as "template written"',
     r"IF lt_rows IS INITIAL AND \( s_num\[\] IS NOT INITIAL OR s_bp\[\] IS NOT INITIAL \)\.")
need('business partners of the selection without a customer / supplier are left out of the file in silence',
     r"ev_nolink = lines\( lt_bp \) - lines\( lt_n \)\.")
# CCBJI, 09.12.2026: the BP grouping is mandatory for a creation, in both programs
need('a creation is accepted without a BP grouping - it is mandatory (CCBJI, 09.12.2026)',
     r"IF p_crt = abap_true\..*?IF p_bpgrp IS INITIAL\.\s*\n\s*MESSAGE 'Creation needs a BP grouping'\(031\) TYPE 'E'\.")
need('a BP grouping that does not exist is accepted on the selection screen',
     r"IF lcl_cfg=>ok_bpgrp\( p_bpgrp \) = abap_false\.\s*\n\s*DATA\(lv_nogrp\) = [^\n]*\n\s*MESSAGE lv_nogrp TYPE 'E'")
need('a new partner is created with another grouping than the one of the selection screen',
     r"bp_control-grouping =\s*\n\s*COND #\( WHEN p_bpgrp IS NOT INITIAL THEN p_bpgrp")
need('a field of the partner\'s general data is offered without a change flag in the API - SAP would ignore it',
     r"METHOD add_bp_gen\..*?OR NOT line_exists\( lt_x\[ table_line = CONV string\( ls_a-fieldname \) \] \)\.\s*\n\s*CONTINUE\.")
need('a field of the partner\'s general data is paired with BUT000 although several fields have its data element',
     r"IF lv_n <> 1 OR line_exists\( lt_used\[ table_line = ls_hit-fieldname \] \)\.\s*\n\s*CONTINUE\.")
need('an identification number or a role of the partner goes through LINE_OF (the customer / supplier side) in BUILD',
     r"IF lcl_cat=>is_bp\( ls_e-grp \) = abap_true\..*?bp_line\( ir_ext = lr_ext is_ent = ls_e \).*?CONTINUE\.\s*\n\s*ENDIF\.")
need('an identification number or role that exists and changes nothing is sent as an empty update line',
     r"IF ls_e-task = gc_ins OR ls_e-task = gc_del\s*\n\s*OR line_exists\( is_obj-chg\[ grp = ls_e-grp key = ls_e-key \] \)\.\s*\n\s*DATA\(lr_bpl\)")
need('a role the file adds is added a second time by the roles of the account group',
     r"IF line_exists\( es_ext-partner-central_data-role-roles\[ data_key = lv_role \] \)\.\s*\n\s*CONTINUE\.")
need('a field of a person is sent to a partner that is an organisation (or the other way round)',
     r"IF lv_bis IS NOT INITIAL AND lv_bis <> lv_bneed\.\s*\n.*?cs_obj-err = abap_true\.")
need('a value of the partner\'s general data that finds no place is dropped in silence',
     r"WHEN 'BPGN'\..*?IF lr_gd IS NOT BOUND OR lr_gx IS NOT BOUND\.\s*\n\s*skip\(")
need('an identification number Excel shortened (12345 for 0012345) is added as a second number',
     r"IF iv_grp = 'BPID' AND iv_num IS NOT INITIAL AND mo_db IS BOUND")
# CCBJI, 08.12.2026: "LFBK-BANKS, -BANKL, -BANKN and LFBK-DTAWS are not
# available in the vendor program - they are in the LSMW template XK01". The
# three are the keys of the bank details and were left out of the list to
# choose from; DTAWS is a field of the general data, named with the bank
# table in the template.
need('the keys of a part (LFBK-BANKS, -BANKL, -BANKN; a role) cannot be chosen for the file - only the number stays out',
     r"DATA\(lv_num\) = lcl_cat=>num_name\( \)\.\s*\n\s*LOOP AT lt_all INTO DATA\(ls_f\) WHERE name <> lv_num\.")
need('a field is not found in the list to choose from under the name the LSMW template has (LFA1-NAME1, LFBK-DTAWS)',
     r"DATA\(lv_also\) = lcl_cat=>also\( ls_f-name \)\..*?lv_text = \|\{ lv_text \} - also \{ lv_also \}\|\.")
need('the PO box postal code under its third LSMW name (POSTCODE2C, BIG_XK01_VENGEN) is refused as not maintained',
     r"\( alias = `POSTCODE2C` name = `ADRC-POST_CODE2` \)")
need('a supplier\'s partner function cannot be given its partner number (WYT3-PARTNER; KNVP-PARTNER on the customer)',
     r"IF is_g-grp = 'PART'\.\s*\n\s*DATA\(ls_p\) = VALUE ty_fld\( name = partner_name\( \) grp = 'PART' tab = is_g-tab")
need('the supplier\'s partner number is read from WYT3-LIFNR - the supplier itself',
     r"ELSE VALUE #\( \( `LIFN2` \) \( `PERNR` \) \( `PARNR` \) \) \)\.")
need('the partner number of a partner function is posted for the customer only',
     r"IF ls_c-fld-name = lcl_cat=>partner_name\( \)\.")
need('a key of the other master record in the file (VKORG in the supplier file of UPD_VEND) stops the whole file',
     r"IF ls_ln-code = `OTHER`\.\s*\n\s*ev_skip = abap_true\.\s*\n\s*ev_note = lsmw_text\(")
need('the instruction keys named with the bank table (LFBK-DTAWS, KNBK-DTAWS) are refused as unknown columns',
     r"\( alias = \|\{ lv_k \}-DTAWS\| name = \|\{ lv_g \}-DTAWS\| \)\s*\n\s*"
     r"\( alias = \|\{ lv_k \}-DTAMS\| name = \|\{ lv_g \}-DTAMS\| \) \) TO lt_a\.")
need('a file with roles or identification numbers only is read as a file without a repeating part - ACTION is ignored',
     r"IF ls_f-key = abap_true AND lcl_cat=>is_bp\( ls_f-grp \) = abap_false\.\s*\n\s*CONTINUE\.\s*\n\s*ENDIF\.\s*\n\s*APPEND ls_f-name TO lt_names\.")
need('the partner\'s name under its BUT000 name (NAME_ORG1) is not led to the name column',
     r"alias = `BUT000-NAME_ORG1` name = `ADRC-NAME1`")

# ---- the minimum a file needs, and saying what a file lacks (03.12.2026)
need('a creation download insists on a choice of fields - it has to give the minimum file without one',
     r"IF p_down = abap_true AND p_chg = abap_true AND s_fld\[\] IS INITIAL\.")
need('the minimum creation file has no company code / reconciliation account or no sales area / purchasing currency',
     r"METHOD minimum\..*?`KNB1-AKONT` ELSE `LFB1-AKONT`.*?`KNVV-WAERS` ELSE `LFM1-WAERS`.*?ENDMETHOD\.")
need('the download is built from the bare choice - a creation without one gets an empty file',
     r"lcl_sel=>complete\( EXPORTING it_names\s+= lcl_sel=>names\( \)")
need('a new record needs name, search term, country and language - they are not added to the file',
     r"IF iv_create = abap_true\.\s*\n\s*APPEND LINES OF VALUE string_table\( \( `ADRC-NAME1` \) \( `ADRC-SORT1` \)\s*\n\s*"
     r"\( `ADRC-COUNTRY` \) \( `ADRC-LANGU` \) \) TO lt_need\.")
need('unknown and missing columns of a file are told in two rounds (the second check is skipped after the first)',
     r"DATA\(lv_cols\) = map_cols\( it_head = lt_head it_rows = lt_rows \)\.\s*\n\s*IF check_cols\( lv_cols \) = abap_false\.")
need('a file that lacks columns is not told so in one line with all of them',
     r"IF lt_miss IS NOT INITIAL\.\s*\n\s*mo_log->add\(.*?column\(s\) are missing")
need('an empty name or country of a new record is left to SAP',
     r"METHOD need_values\..*?\( `ADRC-NAME1` \) \( `ADRC-COUNTRY` \).*?is empty - a new.*?ENDMETHOD\.")
need('a company code new to a record goes to SAP without its reconciliation account',
     r"LOOP AT cs_obj-ent INTO DATA\(ls_e\) WHERE grp = 'COMP' AND task = gc_ins\.\s*\n\s*"
     r"IF line_exists\( cs_obj-chg\[ grp = 'COMP' key = ls_e-key fld-name = lv_ak \] \)\.")
need('the required values of a record are not checked before posting',
     r"validate\( CHANGING cs_obj = <ls_o> \)\.\s*\n\s*need_values\( CHANGING cs_obj = <ls_o> \)\.")

# ---- old LSMW files, checked against the scenario list of 2024-2026 (07.12.2026)
UL2 = open(os.path.join(ROOT, 'tools', 'ccej', 'bp_maint', '60_ul.abap'), encoding='utf-8').read()
HD2 = open(os.path.join(ROOT, 'tools', 'ccej', 'bp_maint', '10_head.abap'), encoding='utf-8').read()
DL2 = open(os.path.join(ROOT, 'tools', 'ccej', 'bp_maint', '50_dl.abap'), encoding='utf-8').read()
for what, text, lit in (
    # one rule for every file - no switch (CCBJI, 08.12.2026: "the code is dynamic, it should pick the header")
    ('the upload has no fixed values for the constants of an LSMW recording', HD2,
     "SELECT-OPTIONS s_const FOR gv_const NO INTERVALS LOWER CASE."),
    ('an empty cell clears the field - a wide LSMW file, mostly empty, would empty every field it does not fill', UL2,
     "IF lv_rawe IS INITIAL OR lv_rawe = gc_keep.\n          CONTINUE."),
    ('a field cannot be emptied any more: #CLEAR is not read', UL2,
     "IF lv_rawe = gc_wipe.\n          CLEAR lv_raw."),
    ('the mark that empties a field is not #CLEAR', HD2, "gc_wipe   TYPE string VALUE '#CLEAR',"),
    ('an empty column stops the file', UL2,
     "      IF col_empty( it_rows = it_rows iv_idx = lv_i ) = abap_true.\n        DATA ls_ef   TYPE ty_fld."),
    ('a required column that is in the file without any value is called "missing"', UL2,
     "WHEN line_exists( mt_empty[ table_line = ls_f-name ] )"),
    ('a file is refused for bank details next to company code data', UL2, "iv_free   = abap_true"),
    ('several repeating parts are taken in a download - one row would stand for several entries', DL2,
     "IF lines( lt_rep ) > 1 AND iv_free = abap_false."),
    ('ACTION is taken in a file with several repeating parts - it could not say which it is for', UL2,
     "IF lines( lt_reps ) > 1 AND mv_act > 0."),
    ('the fixed values are not in the file before its headings are read', UL2,
     "IF add_const( CHANGING ct_head = lt_head ct_rows = lt_rows ) = abap_false."),
    ('a fixed value is taken next to a column of the file for the same field', UL2,
     "already - remove the fixed value or the column"),
    ('a fixed value overwrites a row\'s cells instead of being one more column', UL2,
     "INSERT lv_val INTO <ls_cr>-cells INDEX lv_idx."),
    ('a key cell is read with the value of the key before (LR_V / LV_E not cleared)', UL2,
     "CLEAR: lr_v, lv_e.\n        lcl_val=>to_int( EXPORTING is_f = ls_kv-fld"),
    ('a partner function without its counter column is given counter 000 unseen - the entry is read from the record',
     UL2, "rv = part_entry( is_row = is_row iv_num = iv_num iv_key = rv )."),
    ('the counter rule is applied although the file has the counter column - a file that worked changes meaning', UL2,
     "AND ( col_of( |{ lcl_cat=>grp( 'PART' )-tab }-PARZA| ) = 0 OR lv_repl = abap_true )"),
    ('the counter column is overruled without a partner to be replaced in the row', UL2,
     "lv_repl = xsdbool( lv_oldc IS NOT INITIAL )."),
    ('which entry of a partner function is meant is guessed', UL2, "rv = |{ lv_pre }\\|{ gc_which }|."),
    ('a row that does not say which partner function entry it means is posted', UL2,
     "IF lv_k CS gc_which.\n          mo_log->add("),
    ('a row without a partner function creates an entry with an empty function', UL2,
     "IF own_blank( iv_grp = lv_g iv_key = lv_k ) = abap_true.\n          CONTINUE."),
    ('a blank last key (dunning area) takes the key before it as its value - SPLIT drops an empty last part', UL2,
     "DATA(lv_off) = lines( lcl_cat=>key_names( is_ent-grp ) ) - lines( lt_own )."),
    ('dunning data is created for every company code row although the file gives none', UL2,
     "DELETE cs_obj-ent INDEX lv_oi."),
    ('the country or a flag of a number is sent as the number itself', UL2,
     "ELSEIF ls_c-fld-api = 'COUNTRY' OR ls_c-fld-api = 'STD_NO' OR ls_c-fld-api = 'FLG_NOUSE'\n"
     "                 OR ls_c-fld-api = 'COMM_NOTES'.\n"
     "            APPEND VALUE #( api = ls_c-fld-api val = <lv_new> chg = ls_c ) TO <ls_com>-att."),
    # CCBJI, 08.12.2026: the notes columns of XK02_ADD_COMM / BIG_XK01_VENGEN and
    # the four partners in one row of BIG_XK01_VEN_PU were not taken.
    ('the notes on a number (REMARK_01 ... _03) are sent as a field of the number - SAP keeps them in a line of their own', UL2,
     "IF ls_at-api = 'COMM_NOTES'.\n"
     "          DATA(lr_cn) = new_line( sub( ir = lr_cl iv_path = `REMARK-REMARKS` ) )."),
    ('the address notes (REMARK) are sent as a field of the postal address - SAP keeps them in a line of their own', UL2,
     "IF ls_c-fld-api = 'ADR_NOTES'.\n"),
    ('several partners in one row (GPARN_01 ... _04) are not read as entries of their own', UL2,
     "IF split_partners( CHANGING ct_head = lt_head ct_rows = lt_rows ) = abap_false."),
    ('a partner of a numbered column without its function is posted without one', UL2,
     "iv_msg = |Partner { lv_par } has no partner function: fill column PARVW_{ ls_set-nn }, | &&"),
    # CCBJI, 09.12.2026: new contact persons (BIG_XK01_VENGEN, XD02_CRT_VISIT).
    ('a new contact person is created without asking whether the record has one of that name - a file uploaded twice doubles it', UL2,
     "          SELECT SINGLE parnr FROM knvk\n"
     "            WHERE @@NUMTYPE@@ = @lv_n AND name1 = @lv_last AND namev = @lv_first\n"
     "            INTO @lv_have.\n"
     "          IF sy-subrc = 0 AND lv_have IS NOT INITIAL.\n"),
    ('a test run creates the business partner of a contact person', UL2,
     "        IF p_test = abap_true.\n"
     "          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'I'\n"
     "                       iv_msg = |Contact person { lv_who } would be created as a business partner and linked | &&\n"
     "                                |(test run)| ).\n"
     "          CONTINUE.\n"),
    ('the contact person is linked without the relationship category "has contact person"', UL2,
     "put( ir = lr_rel iv_path = `HEADER-OBJECT_INSTANCE-RELAT_CATEGORY`           iv_val = gc_cprel )."),
    ('the relationship category of a contact person is not BUR001', HD2,
     "gc_cprel   TYPE c LENGTH 6 VALUE 'BUR001',"),
    ('a person that could not be linked is reported as a contact person created', UL2,
     "        IF post( is_ext = ls_x is_obj = ls_po ) = abap_false.\n"
     "          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'E'\n"
     "                       iv_msg = |Business partner { lv_pbp ALPHA = OUT } ({ lv_who }) was created, but could NOT be | &&\n"),
    ('"Contact person created" is said without reading the contact of the customer / supplier', UL2,
     "        IF sy-subrc <> 0 OR lv_have IS INITIAL.\n"
     "          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'W'\n"),
    ('a file with the number and contact persons only is refused as "key columns only"', UL2,
     "IF p_chg = abap_true AND lt_names IS INITIAL AND rv = abap_true AND iv_known = abap_true\n"
     "       AND mt_cp IS INITIAL.\n"),
    ('the fixed value CONTACT_GROUPING is read as a column of the file', UL2,
     "      IF lv_pn = `CONTACT_GROUPING`.\n        CONTINUE.\n      ENDIF.\n"),
    ('the columns of a new contact person stay in the file - they are refused as fields SAP does not have', UL2,
     "    LOOP AT lt_cols INTO lv_col.\n"
     "      IF lv_col > 0.\n"
     "        MODIFY ct_head FROM lv_blank INDEX lv_col.\n"),
    ('an exception while a contact person is created is not caught - the run ends in a short dump and leaves the buffers filled', UL2,
     "        CATCH cx_root INTO DATA(lx_cp).\n"
     "          discard( ).\n"),
    ('a contact person whose record was not posted is dropped without a word', UL2,
     "LOOP AT mt_cp INTO DATA(ls_left) WHERE done = abap_false."),
    ('a record that changes nothing but has new contact persons is left as "No change"', UL2,
     "        IF has_contacts( ls_o ) = abap_true.\n"
     "          IF add_contacts( is_obj = ls_o iv_num = ls_o-num iv_obj = lv_obj ) = abap_true.\n"),
    ('contact data without a last name is dropped without a word', UL2,
     "      ELSEIF ls_cp-first IS NOT INITIAL OR ls_cp-abtnr IS NOT INITIAL OR ls_cp-pafkt IS NOT INITIAL.\n"
     "        mo_log->add( iv_row = <ls_r>-row iv_field = ct_head[ lv_cl ] iv_type = 'E'\n"),
    ('the country or a flag of a number the record does not have is sent as an empty new number', UL2,
     "IF ls_cm-cons IS INITIAL AND ls_cm-xval = abap_false AND ls_cm-att IS NOT INITIAL."),
):
    if lit not in text:
        fail.append(what)
# KNVK-PARNR is NUMC: ALPHA in a string template takes character fields only
if re.search(r'\{ lv_have ALPHA', UL2):
    fail.append('the contact number (NUMC) is printed with ALPHA, which is for character fields - convert it to a string first')
if re.search(r'p_lsmw', UL2 + HD2, re.I):
    fail.append('the upload still has the switch "File in LSMW layout" - one rule holds for every file (08.12.2026)')
if re.search(r'confirm_clears|POPUP_TO_CONFIRM', UL2):
    fail.append('the upload still asks one question for all cleared fields - a field is emptied by #CLEAR only')

# ---- 14.12.2026: the driver's transportation planning point of SAP DSD (LSMW XD02_CCEJ_TPPT, TPLST_01).
# Classed with ORTEC LEO and not offered; it is SAP's own data, written by DSD's save function after the save.
need('the driver\'s transportation planning point (SAP DSD, /DSD/RP_DRVTPLST-TPLST) is not offered to the customer',
     r"METHOD add_dsd\..*?IF gc_side <> 'C'\.\s*RETURN\..*?ddic\( gc_dsdtab \).*?ls_df-dsd = abap_true\..*?add\( ls_df \)\.")
need('the driver\'s transportation planning point is never added to the field list (ADD_DSD not called for the general data)',
     r"IF is_g-grp = 'CENT'\.\s*add_dsd\( \)\.")
need('the planning point is sent in the business partner request - the interface has no place for it',
     r"LOOP AT is_obj-chg INTO DATA\(ls_c\)\.\s*IF ls_c-fld-dsd = abap_true OR ls_c-fld-ukm = abap_true "
     r"OR ls_c-fld-cpn = abap_true\.\s*CONTINUE\.\s*ENDIF\.")
need('the planning point is not read from its own table - every driver shows an empty cell / every value a change',
     r"lr_rec = rec\( iv_grp = COND #\( WHEN is_f-dsd = abap_true THEN 'DSDT'\s*"
     r"WHEN is_f-ukm = abap_true THEN 'UKMC'\s*WHEN is_f-isj = abap_true THEN 'ISJH'\s*ELSE is_f-grp \)")
need('the driver\'s other DSD data (licences, lock times, geo coordinates, vehicle space data) is sent as a change '
     '- the save function may overwrite it',
     r"i_upd_vso_cust\s*= space\s*i_upd_dsd_drvtplst = 'U'\s*i_upd_dsd_drvlic\s*= space\s*"
     r"i_upd_dsd_drvlock\s*= space\s*i_upd_dsd_geo\s*= space")
need('the geo coordinates / vehicle space data handed to the save function are not those of the driver (a miss not cleared)',
     r"SELECT SINGLE \* FROM \(lv_tvso\) WHERE kunnr = @lv_kunnr INTO @<ls_vso>\.\s*IF sy-subrc <> 0\.\s*CLEAR <ls_vso>\."
     r".*?SELECT SINGLE \* FROM \(lv_tgeo\) WHERE kunnr = @lv_kunnr INTO @<ls_geo>\.\s*IF sy-subrc <> 0\.\s*CLEAR <ls_geo>\.")
need('the planning point is not written after the save, or a failure leaves it half done without a word',
     r"METHOD dsd_direct\..*?CALL FUNCTION '/DSD/RP_CUST_SAVE_DEBI_DATA'.*?BAPI_TRANSACTION_COMMIT.*?"
     r"IF lv_why IS NOT INITIAL\.\s*discard\( \)\.\s*mo_log->add\(.*?iv_msg = \|NOT written")
need('a planning point the driver already has is deleted and inserted again',
     r"IF lv_tplst IS NOT INITIAL AND <lv_otp> = lv_tplst\.\s*lv_have = abap_true\.\s*CONTINUE\.")
need('the work fields of the planning point carry over from the record before',
     r"CLEAR: lv_why, lv_dgone, lv_kunnr, lv_tplst\.")
# ---- 14.12.2026: the risk class of SAP Credit Management (LSMW UPD_RSK_CLS, RISK_CLASS) and the names of
# existing contact persons (KNVK-NAME1 / NAMEV). Neither is in the customer / supplier interface: both are
# written after the save - the risk class through the credit management classes, the names on the contact's
# own business partner.
need('the risk class (SAP Credit Management, UKMBP_CMS-RISK_CLASS) is not offered to the customer',
     r"METHOD add_ukm\..*?IF gc_side <> 'C'\.\s*RETURN\..*?ddic\( gc_ukmtab \).*?ls_uf-ukm = abap_true\..*?add\( ls_uf \)\.")
need('the risk class is never added to the field list (ADD_UKM not called for the general data)',
     r"IF is_g-grp = 'CENT'\.\s*add_dsd\( \)\.\s*add_ukm\( \)\.")
need('the risk class is not read for the download - every customer shows an empty cell / every value a change',
     r"METHOD load_ukm\..*?INNER JOIN ukmbp_cms AS c ON c~partner = b~partner.*?put\( iv_grp = 'UKMC'")
need('the risk class is written for a partner without credit data - a credit profile would be invented',
     r"METHOD ukm_direct\..*?SELECT SINGLE \* FROM ukmbp_cms WHERE partner = @lv_bp INTO @ls_cms0\.\s*"
     r"IF sy-subrc <> 0\.\s*CLEAR ls_cms0\.\s*lv_why = ")
need('the risk class is not written through the credit management classes (read, set, save, commit)',
     r"METHOD ukm_direct\..*?cl_ukm_facade=>create\(.*?get_bupa_factory\( \).*?get_business_partner\( lv_bp \).*?"
     r"get_bp_cms\(.*?ls_ucms-risk_class = lv_rc\..*?set_bp_cms\( is_bp_cms = ls_ucms \).*?"
     r"CALL METHOD lo_ubf->save_all.*?failed\s*= 1.*?BAPI_TRANSACTION_COMMIT")
need('the risk class is not read again after the save, or a failure is not said',
     r"SELECT SINGLE risk_class FROM ukmbp_cms WHERE partner = @lv_bp INTO @lv_rnow\.\s*IF sy-subrc <> 0\..*?"
     r"ELSEIF lv_rnow <> lv_rc\..*?IF lv_why IS NOT INITIAL\.\s*discard\( \)\.\s*mo_log->add\(.*?iv_msg = \|NOT written")
need('the credit data of a partner stays in the buffer of the credit management classes for the next record',
     r"IF lo_ubf IS BOUND\.\s*TRY\.\s*lo_ubf->free_all\( \)\.")
need('the last / first name of a contact person is not offered (KNVK-NAME1 / NAMEV: "missing in Choose fields")',
     r"IF is_g-grp = 'CONT' AND \( ls_d-fieldname = 'NAME1' OR ls_d-fieldname = 'NAMEV' \)\.\s*"
     r"ls_f-cpn = abap_true\.\s*add\( ls_f \)\.\s*CONTINUE\.")
need('a file downloaded with contact numbers and names is refused on upload',
     r"IF lv_parnr = abap_true\.\s*LOOP AT ct_rows INTO DATA\(ls_pr\)\..*?ENDLOOP\.\s*RETURN\.\s*ENDIF\.\s*"
     r"(?:\s*\"[^\n]*\n)*\s*IF lv_cl = 0\.")
need('the name of an existing contact person is not written to the contact\'s own business partner',
     r"METHOD cpn_direct\..*?FROM cvi_cust_ct_link WHERE customer_cont = @lv_parnr INTO @lv_pg\..*?"
     r"FROM cvi_vend_ct_link WHERE vendor_cont = @lv_parnr INTO @lv_pg\.\s*ENDIF\.\s*"
     r"IF sy-subrc <> 0 OR lv_pg IS INITIAL\.\s*CLEAR lv_pg\.\s*lv_why = .*?BP_PERSON-LASTNAME.*?"
     r"post\( is_ext = ls_p is_obj = ls_po \) = abap_false")
need('the last name of a contact person can be emptied - its business partner needs one',
     r"ELSEIF lv_hl = abap_true AND lv_last IS INITIAL\.\s*lv_why = ")
need('the work fields of a contact person\'s name carry over to the next contact',
     r"CLEAR: lv_why, lv_parnr, lv_pg, lv_pbp, lv_last, lv_first, lv_hl, lv_hf, ls_nrow, ls_p, ls_po, lr_p\.\s*ENDLOOP\.")
need('a change that is only a risk class or a contact name is sent through the business partner request empty',
     r"IF ls_oc-fld-bas = abap_false AND ls_oc-fld-dsd = abap_false\s*AND ls_oc-fld-ukm = abap_false "
     r"AND ls_oc-fld-cpn = abap_false\s*AND ls_oc-fld-isj = abap_false\.")
# ---- 14.12.2026: the file of LSMW object UPD_RSK_CLS names its records by business partner (column BP).
need('a file that names its records by business partner (column BP of UPD_RSK_CLS) is not read',
     r"IF bp_column\( CHANGING ct_head = lt_head ct_rows = lt_rows \) = abap_false\.\s*mo_log->show\(.*?\(034\) \)\.\s*RETURN\.")
need('a business partner without a customer, or with several, is not refused - another record could be changed',
     r"lt_bn = lcl_cfg=>nums_of_bp\( lt_bq \)\.\s*IF lines\( lt_bn \) <> 1\.\s*mo_log->add\(.*?iv_type = 'E'.*?"
     r"rv = abap_false\.")
need('a row without a business partner in a BP file goes on without a number - a new record could be created',
     r"IF lv_bv IS INITIAL\.\s*mo_log->add\([^.]*?the record cannot be found\| \)\.\s*rv = abap_false\.\s*CONTINUE\.")
need('the business partner of one row carries over to the next',
     r"MODIFY <ls_br>-cells FROM lt_bn\[ 1 \] INDEX lv_bi\.\s*CLEAR: lv_bv, lv_bp, lt_bn, lt_bq\.\s*ENDLOOP\.")
# ---- 14.12.2026: the invoice summary data of Japan (IS-JP, table ISJPHIERARCHY; LSMW UPD_BIL, UPD_INV_SUM_BIL,
# ASG_VIR_ACC). A table of its own on the BP tab "Ctry-Spec. Enh.": it goes through the BP interface's route
# for such tables (MAINTAIN_NON_CORE_VALUE -> EXT_APPL_DATA; signature read from the class in Q4R), never by a
# write of the table itself.
need('the invoice summary data of Japan (ISJPHIERARCHY) is not offered with the company code data',
     r"METHOD add_isj\..*?IF gc_side <> 'C'\.\s*RETURN\..*?ddic\( gc_isjtab \).*?iv_grp = 'COMP'.*?ls_jf-isj  = abap_true\."
     r"\s*ls_jf-qual = abap_true\..*?add\( ls_jf \)\.")
need('the invoice summary data is never added to the field list (ADD_ISJ not called for the company code data)',
     r"IF is_g-grp = 'COMP'\.\s*add_isj\( \)\.")
need('a field of ISJPHIERARCHY takes over a plain column name of another part (BANKS of the bank details)',
     r"ls_jf-qual = abap_true\.")
need('the invoice summary data is not read for the download, or not under its company code',
     r"METHOD load_isj\..*?SELECT \* FROM \(gc_isjtab\)\s*WHERE kunnr IN @lt_jk.*?CATCH cx_root INTO DATA\(lx_isj\)\.\s*"
     r"APPEND \|Table.*?TO mt_err\..*?put\( iv_grp = 'ISJH' iv_num = CONV string\( <lv_jku> \) "
     r"iv_key = condense\( CONV string\( <lv_jbu> \) \)")
need('the invoice summary data is sent in the customer request - the customer structures have no place for it',
     r"IF ls_c-fld-isj = abap_true\.\s*CONTINUE\.\s*ENDIF\.")
need('the invoice summary data is not handed to the BP interface (MAINTAIN_NON_CORE_VALUE -> EXT_APPL_DATA -> POST)',
     r"METHOD isj_direct\..*?cl_md_bp_maintain=>maintain_non_core_value\(\s*EXPORTING i_tabname\s*= lv_jtn\s*"
     r"i_table\s*= <lt_jall>\s*IMPORTING et_table_ext = lt_jext\s*e_messages\s*= lt_jmsg \)\..*?"
     r"ls_jx-ext_appl_data = lt_jext\..*?post\( is_ext = ls_jx is_obj = ls_jpo \) = abap_false")
need('the invoice summary data of the customer\'s other company codes is not handed over as it stands',
     r"SELECT \* FROM \(gc_isjtab\)\s*WHERE kunnr = @lv_kunnr\s*ORDER BY PRIMARY KEY\s*INTO TABLE @<lt_jall>\.")
need('a message of MAINTAIN_NON_CORE_VALUE is passed over',
     r"LOOP AT lt_jmsg INTO DATA\(ls_jm\) WHERE type CA 'EAX'\.\s*lv_why = ")
need('the invoice summary data is not read again after the save, or what did not arrive is not said',
     r"INTO TABLE @<lt_jnow>\..*?IF sy-subrc = 0 AND <lv_jnf> <> <lv_jwant>\.\s*lv_jbad = .*?"
     r"IF lv_jbad IS NOT INITIAL\.\s*mo_log->add\(.*?iv_type = 'W'.*?iv_msg = \|NOT written")
need('ISJPHIERARCHY is written by the program itself - master data goes through the BP interface only',
     r"^(?!.*(?:INSERT|UPDATE|MODIFY|DELETE FROM)\s+\(?\s*(?:gc_isjtab|isjphierarchy)\b)", re.S | re.I)
need('the work fields of one invoice summary field carry over to the next',
     r"CLEAR: ls_j3, lv_jbad, lv_jhit\.\s*ENDLOOP\.")
need('BANKS / BANKL of a virtual account file (ASG_VIR_ACC) are read as bank details',
     r"METHOD isj_columns\..*?IF lv_cv = 0 OR lv_cn > 0 OR \( lv_cs = 0 AND lv_cl = 0 \)\.\s*RETURN\..*?"
     r"\|\{ gc_isjtab \}-BANKS\|.*?\|\{ gc_isjtab \}-BANKK\|")
need('the bank columns of a virtual account file are never looked at (ISJ_COLUMNS not called before the columns are read)',
     r"isj_columns\( CHANGING ct_head = lt_head \)\.\s*(?:\"[^\n]*\n\s*)*join_lines\(")
# ---- 15.12.2026 (M4R): "Bank key 1001 does not exist for country JP" for a new supplier whose file lost the
# leading zeros of bank key (0001001) and account (0202108). The code claimed to fill a bank key up from its
# check table - KNBK / LFBK-BANKL has none in the dictionary (looked up 15.12.2026), so nothing was filled up.
need('the bank key of a new bank account is not read from the bank master when the file lost its leading zeros',
     r"METHOD bank_key_full\..*?IF bank_exists\( iv_banks = iv_banks iv_bankl = rv \) = abap_true\.\s*RETURN\..*?"
     r"WHILE lv_w <= 15\..*?IF bank_exists\( iv_banks = iv_banks iv_bankl = lv_pad \) = abap_true\.\s*"
     r"lv_hits = lv_hits \+ 1\..*?ENDWHILE\.\s*IF lv_hits = 1\.\s*rv = lv_hit\.\s*ENDIF\.\s*ENDMETHOD\.")
need('an account number is filled up with zeros although the country gives no exact length for it',
     r"METHOD bank_acct_len\..*?SELECT SINGLE lnbkn, prbkn FROM t005 WHERE land1 = @lv_land INTO \(@lv_len, @lv_rule\)\."
     r"\s*IF sy-subrc <> 0\.\s*RETURN\.\s*ENDIF\..*?"
     r"IF lv_rule = '3' OR lv_rule = '4' OR lv_rule = '7' OR lv_rule = '8'\.\s*rv = lv_len\.")
need('the leading zeros of bank key and account number of a new bank account are not restored (ROW_KEY)',
     r"IF iv_grp = 'BANK'\s*AND \( iv_num IS INITIAL OR mo_db IS NOT BOUND\s*OR mo_db->rec\( iv_grp = 'BANK' "
     r"iv_num = iv_num iv_key = rv \) IS NOT BOUND \)\..*?"
     r"lv_zl = lcl_cfg=>bank_key_full\( iv_banks = lv_z1 iv_bankl = lv_z2 \)\..*?"
     r"lv_zlen = lcl_cfg=>bank_acct_len\( lv_z1 \)\.\s*IF lv_zlen > 0 AND strlen\( lv_z3 \) < lv_zlen\.\s*"
     r"lv_zn = \|\{ lv_z3 WIDTH = lv_zlen ALIGN = RIGHT PAD = '0' \}\|\..*?rv = lv_zkey\.")
need('restored leading zeros of a bank account are not said in the list',
     r"IF NOT line_exists\( mt_zero\[ table_line = lv_zonce \] \)\.\s*APPEND lv_zonce TO mt_zero\.\s*"
     r"mo_log->add\(.*?iv_type = 'I'\s*iv_msg = \|Leading zeros restored")
need('the rows whose zeros were restored carry over from one file to the next',
     r"CLEAR: mt_col, mv_act, mv_old, mt_empty\.\s*CLEAR mt_zero\.")
if re.search(r"123 for bank key 0000123", RAW):
    fail.append('the code still says a bank key is filled up from its check table - KNBK / LFBK-BANKL has none')
# ---- 15.12.2026: leading zeros, every field, Create and Change ("check all other fields also"). Three ways
# they were lost or did harm: (1) the workbook's cells were in the General format - a cell a user typed into
# became a number; (2) in a change a value that was SAP's without its zeros was taken for a new value and
# overwrote it (any field without a check table: postal code, telephone number, account number ...); (3) the
# entry of a repeating part was matched by leading zeros for bank details and identification numbers only.
need('the workbook\'s cells are not in the text format - a cell a user types into turns 0001001 into 1001',
     r'<c r="\{ lcl_util=>col_letter\( lv_col \) \}\{ iv_row \}" s="1" t="s">')
need('the workbook\'s columns are not in the text format - what is typed into an empty cell loses its leading zeros',
     r'<cols><col min="1" max="16384" width="18" style="1" customWidth="1"/></cols>')
need('the workbook has no text format for its cells and columns to use (number format 49)',
     r'<cellXfs count="2">.*?<xf numFmtId="49" fontId="0" fillId="0" borderId="0" xfId="0" applyNumberFormat="1"/></cellXfs>')
need('a value that is SAP\'s without its leading zeros is taken for a change and overwrites SAP\'s value',
     r"lv_same = xsdbool\( <lv_new> = <lv_cur> \)\.\s*IF lv_same = abap_false AND ls_f-inttype = 'C'\s*"
     r"AND zeros_only\( iv_file = <lv_new> iv_sap = <lv_cur> \) = abap_true\.\s*zero_kept\(.*?\)\.\s*"
     r"lv_same = abap_true\.")
need('"the same but for leading zeros" takes more than missing leading zeros for the same (digits of the file only)',
     r"METHOD zeros_only\..*?IF lv_zf IS INITIAL OR lv_zf CN '0123456789' OR strlen\( lv_zs \) <= strlen\( lv_zf \)\.\s*"
     r"RETURN\..*?IF lv_zs\(lv_zd\) CO '0' AND lv_zs\+lv_zd = lv_zf\.\s*rv = abap_true\.")
need('values read as SAP\'s for their leading zeros are not said in the list',
     r"LOOP AT mt_zsame INTO DATA\(ls_zs\)\.\s*mo_log->add\(.*?iv_type = 'I'.*?without its leading")
need('the values read as SAP\'s carry over from one file to the next',
     r"CLEAR mt_zero\.\s*CLEAR mt_zsame\.")
need('an entry of the record that differs from the row\'s key only by leading zeros is not that entry '
     '(company code, sales area, tax classification, unloading point, dunning area, withholding tax type)',
     r"IF iv_grp <> 'BANK' AND iv_grp <> 'BPID' AND iv_grp <> 'PART' AND iv_grp <> 'CENT'\s*"
     r"AND iv_num IS NOT INITIAL AND mo_db IS BOUND AND rv CN '\|'\s*"
     r"AND mo_db->rec\( iv_grp = iv_grp iv_num = iv_num iv_key = rv \) IS NOT BOUND\..*?"
     r"IF alike\( iv_a = lt_gs\[ sy-tabix \] iv_b = lv_gfp \) = abap_false\..*?IF lv_ghits = 1\.\s*rv = lv_ghit\.")
need('a new postal code without its leading zeros is not filled up to the country\'s exact length',
     r"METHOD post_len\..*?SELECT SINGLE lnplz, prplz FROM t005 WHERE land1 = @lv_pland INTO \(@lv_plen, @lv_prule\)\."
     r".*?IF lv_prule = '3' OR lv_prule = '4' OR lv_prule = '7' OR lv_prule = '8'\.\s*rv = lv_plen\.")
need('SAP\'s own rule for a field without a check table is not asked (ZERO_RULE: postal code, bank control key)',
     r"IF lv_fix = lv_val\..*?DATA\(lv_zr\) = zero_rule\(.*?IF lv_zr IS NOT INITIAL AND lv_zr <> lv_val\.\s*"
     r"mo_log->add\(.*?iv_type = 'I'.*?Leading zeros restored.*?lv_fix = lv_zr\.")
need('a postal code is filled up without the address\'s country',
     r"READ TABLE it_ctx INTO DATA\(ls_rc\) WITH TABLE KEY fld = 'COUNTRY'\..*?IF lv_rland IS INITIAL\.\s*RETURN\.")
need('an account number of Japan is not filled up to its seven digits where T005 only gives a maximum length '
     '(M4R: 0202108 of the file as 202108 stayed 202108)',
     r"IF rv = 0 AND lv_land = 'JP'\.\s*rv = 7\.")
# ---- 15.12.2026 (M4R): "507F013001 does not exist - choose Create to create it" - "not sure why it is giving
# error". The line said neither where the number was looked for nor what was found instead.
need('"does not exist" does not say in which client, system and table the number was looked for',
     r"does not exist as \{ COND string\( WHEN gc_side = 'C' THEN `customer`\s*ELSE `supplier` \) \} "
     r"in client \{ sy-mandt \} of system \{ sy-sysid \} \|.*?why_missing\( <ls_o>-num \)")
need('"does not exist" does not say when the number is the other master record\'s or a business partner\'s',
     r"METHOD why_missing\..*?FROM lfa1 WHERE lifnr = @lv_n10 INTO @lv_hit\..*?FROM kna1 WHERE kunnr = @lv_n10 "
     r"INTO @lv_hit\.\s*ENDIF\.\s*IF sy-subrc = 0 AND lv_hit = abap_true\..*?"
     r"SELECT SINGLE partner FROM but000 WHERE partner = @lv_bp INTO @lv_bp\.\s*IF sy-subrc = 0\..*?"
     r"lt_own = lcl_cfg=>nums_of_bp\( lt_bq \)\.")

# ---- the version on the selection screen (CCBJI, 17.12.2026) -----------------
# Twice a fault was reported from M4R that the current version no longer had:
# the system still ran the version before. The screen shows the version, and
# the version is the date of the newest change note of the header.
need('the selection screen does not show the program version - a screenshot cannot say which version a '
     'system runs (CCBJI, M4R, 17.12.2026)',
     r"SELECTION-SCREEN COMMENT /1\(60\) cm_ver\..*"
     r"DATA\(lv_ver\) = CONV string\( 'Program version &1'\(035\) \)\.\s*\n\s*"
     r"REPLACE '&1' IN lv_ver WITH gc_version\.\s*\n\s*cm_ver = lv_ver\.")
_ver = re.search(r"CONSTANTS gc_version TYPE string VALUE '(\d\d)\.(\d\d)\.(\d{4})(?:/\d+)?'\.", RAW)
_head = RAW.split('\nREPORT ')[0]
_dates = [(y, m, d) for d, m, y in re.findall(r'(\d\d)\.(\d\d)\.(20\d\d)', _head)]
if not _ver:
    fail.append('the program has no version (GC_VERSION, dd.mm.yyyy)')
elif _dates and (_ver.group(3), _ver.group(2), _ver.group(1)) != max(_dates):
    _n = max(_dates)
    fail.append('the version on the selection screen (%s.%s.%s) is not the date of the newest change note in '
                'the header (%s.%s.%s) - a changed program would show the version of the one before'
                % (_ver.group(1), _ver.group(2), _ver.group(3), _n[2], _n[1], _n[0]))

# ---- a message longer than an ALV grid cell shows (CCBJI, M4R, 24.12.2026) ----
# "Partner function WE with partner 0500000217 is NOT copied to 0803/Z1/Z0: SAP does not take the partner there.
# SAP: Customer 5000" - the list ended there. The grid shows 128 characters of a cell (SAP Notes 422660, 857823).
_show = re.search(r"METHOD show\.(.*?)ENDMETHOD\.", RAW, re.S)
_show = _show.group(1) if _show else ''
if re.search(r"t_table\s+= mt_log", _show):
    fail.append('the result list hands its lines to the ALV grid as they are - a message over 128 characters '
                'loses its end (CCBJI, M4R, 24.12.2026)')
need('a long message of the result list is not continued in further lines',
     r"CONSTANTS lc_w TYPE i VALUE 120\..*?WHILE strlen\( lv_rest \) > lc_w\..*?APPEND ls_out TO lt_out\..*?"
     r"ENDWHILE\..*?t_table\s+= lt_out \)\.")
need('the rest of a long message is dropped after its last full line',
     r"ELSEIF lv_rest IS NOT INITIAL\.\s*\n\s*ls_out-msg = `\.\.\. ` && lv_rest\.\s*\n\s*APPEND ls_out TO lt_out\.")
need('a message that fits is not shown, or shown twice',
     r"IF lv_more = abap_false\.\s*\n\s*APPEND ls_out TO lt_out\.\s*\n\s*ELSEIF")
if len(re.findall(r"CLEAR: ls_out, lv_rest, lv_head, lv_cut, lv_sp, lv_more\.", _show)) < 2:
    fail.append('the lines of the result list carry the text or the cut of the line before - not cleared at the '
                'start and at the end of each line')

if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
print('clean - the CCBJI programs put bank details, new communication, tax numbers and the industry on the '
      'business partner, discard after validation, empty SAP\'s buffers after every record, read every record '
      'again after the save and read shortened codes as the system has them')
