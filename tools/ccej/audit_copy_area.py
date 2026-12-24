"""A further sales area / purchasing organisation for an existing record (CCBJI, 22.12.2026).

CCBJI uploaded, in Change, a file of four columns - customer, sales
organisation, distribution channel, division - to extend three customers to
another sales area. The program answered "The file has key columns only - add
the columns of the fields to change": true, and no help - it did not say how a
sales area is added. And a new sales area named next to other columns, with
nothing for itself, would have been sent to SAP empty.

A change file now names the new sales area in its key columns and, in column
COPY_FROM, the one to copy from (0801/Z1/Z0) - LCL_UL=>COPY_AREA takes its
fields and its partner functions from that one, as XD01 / XK01 "with
reference" do. This audit holds, in tools/ccej/bp_maint/*.abap:

  - the column has a name, is read as a column of its own (no field of the
    record), and its position does not stay from one file to the next;
  - the change download writes the column itself next to the sales area
    keys, each row with its own sales area - and a row uploaded as it was
    downloaded copies nothing and is no error;
  - it is refused in a creation, and without the key columns of the new one;
  - a file of key columns only is still refused without it - with the way to
    add a sales area in the message;
  - nothing is copied to a sales area the record has already, and one that
    is not there to copy from leaves the record with an error - never with a
    copy of nothing;
  - what the row gives for the new sales area stays; the deletion flag is not
    copied;
  - the partner functions of the sales area copied from are added (SAP's
    interface does not add the mandatory ones itself), only those of that
    sales area, and one the file names itself stays;
  - the copy is made after the row is compared and before its values are
    checked, so a copied value that does not fit the new sales area is said;
  - a new sales area with no data at all - not copied, no column - is
    refused instead of being sent empty;
  - nothing of one row's copy reaches the next row;
  - a required field SAP refuses the record for (CVI_API 003, FSBP_GENERIC
    008) is said as the column of the file: missing or empty, and that the
    new sales area / company code cannot be added without it;
  - a new sales area without COPY_FROM and without data is not posted, but
    SAP's check is asked - VALIDATE_SINGLE only, buffers discarded - and
    its required fields are listed as the columns to add;
  - sales office, sales group and delivering plant hang on organisational
    units: the change download gives their columns, and a copied one that
    is not assigned to the new sales area is an error on the row that names
    the column and what is assigned - before SAP refuses the record.

    python3 tools/ccej/audit_copy_area.py
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
P = os.path.join(ROOT, 'tools', 'ccej', 'bp_maint')
HEAD = open(os.path.join(P, '10_head.abap'), encoding='utf-8').read()
UL = open(os.path.join(P, '60_ul.abap'), encoding='utf-8').read()
DL = open(os.path.join(P, '50_dl.abap'), encoding='utf-8').read()
fail = []


def body(name):
    m = re.search(rf'\n  METHOD {name}\.\n(.*?)\n  ENDMETHOD\.', UL, re.S)
    return m.group(1) if m else ''


def need(what, text, pat):
    if not re.search(pat, text, re.S):
        fail.append(what)


CA, MC, CC, NV, RUN = body('copy_area'), body('map_cols'), body('check_cols'), body('need_values'), body('run')
if not CA:
    fail.append('LCL_UL has no method COPY_AREA - a new sales area cannot be created as the copy of another')

need('the column of the sales area to copy from has no name in the program (GC_COPY)', HEAD,
     r"gc_copy\s+TYPE string VALUE 'COPY_FROM',")
need('COPY_FROM is not read as a column of its own - it would be refused as a field SAP does not have', MC,
     r"IF to_upper\( lv_hc \) = gc_copy\.\s*\n\s*IF col_empty\( it_rows = it_rows iv_idx = lv_i \) = abap_true\."
     r".*?ELSE\.\s*\n\s*mv_copy = lv_i\.\s*\n\s*ENDIF\.\s*\n\s*CONTINUE\.")
need('the COPY_FROM column of one file stays for the next file (MV_COPY not cleared in MAP_COLS)',
     MC.split('LOOP AT it_head')[0], r"\n\s*CLEAR mv_copy\.")
need('COPY_FROM is taken in a creation - a new record has no sales area to copy from', CC,
     r"IF mv_copy > 0\.\s*\n\s*IF p_crt = abap_true\.\s*\n\s*mo_log->add\( iv_field = gc_copy iv_type = 'E'"
     r".*?rv = abap_false\.")
need('COPY_FROM is taken without the key columns of the new sales area / purchasing organisation', CC,
     r"LOOP AT lcl_cat=>key_names\( lv_cg \) INTO DATA\(lv_ck\)\.\s*\n\s*IF col_of\( lv_ck \) = 0\.\s*\n\s*"
     r"mo_log->add\( iv_field = gc_copy iv_type = 'E'.*?rv = abap_false\.")
need('a change file of key columns only is posted, or refused although it has COPY_FROM', CC,
     r"AND mt_cp IS INITIAL\.\s*\n\s*IF mv_copy = 0\.\s*\n\s*mo_log->add\( iv_type = 'E'.*?rv = abap_false\.\s*\n"
     r"\s*ENDIF\.\s*\n\s*ENDIF\.")
need('"key columns only" does not say how a sales area is added (CCBJI, 22.12.2026)', CC,
     r"\|The file has key columns only - there is nothing to change\. \|.*?"
     r"\|Then add column \{ gc_copy \} with the one to copy from, or the columns of its fields\|")
need('the copy is not made between COMPARE and VALIDATE - a copied value that does not fit is not checked', RUN,
     r"compare\( CHANGING cs_obj = <ls_o> \)\.\s*\n\s*copy_area\( CHANGING cs_obj = <ls_o> \)\.\s*\n\s*"
     r"validate\( CHANGING cs_obj = <ls_o> \)\.")
need('the partner functions of the sales area copied from are not read (PART not among the parts read)', RUN,
     r"IF mv_copy > 0 AND NOT line_exists\( lt_g\[ table_line = `PART` \] \)\.\s*\n\s*APPEND `PART` TO lt_g\.")
need('COPY_AREA works on a record that does not exist, or without the column', CA,
     r"^\s*IF mv_copy = 0 OR mo_db IS NOT BOUND OR cs_obj-exists = abap_false\.\s*\n\s*RETURN\.")
need('a row with COPY_FROM and no new sales area is not refused', CA,
     r"IF lv_new CO '\|'\.\s*\n\s*mo_log->add\(.*?iv_type = 'E'.*?cs_obj-err = abap_true\.\s*\n\s*CONTINUE\.")
need('COPY_FROM is not read as a key cell of the file is read (ROW_KEY) - 801 would not be 0801', CA,
     r"lv_ref\s*= row_key\( is_row = ls_fake iv_grp = lv_ag \)\.")
need('a row as the download wrote it (COPY_FROM = its own sales area) is refused or copied - it is a plain change; '
     'only a new sales area named as its own source is an error', CA,
     r"IF lv_ref = lv_new\.\s*\n\s*IF line_exists\( cs_obj-ent\[ grp = lv_ag key = lv_new task = gc_ins \] \)\.\s*\n"
     r"\s*mo_log->add\(.*?iv_type = 'E'.*?cs_obj-err = abap_true\.\s*\n\s*ENDIF\.\s*\n\s*CONTINUE\.\s*\n\s*ENDIF\.")
need('a sales area the record has already is copied over', CA,
     r"IF ls_ae-task <> gc_ins\.\s*\n\s*mo_log->add\(.*?iv_type = 'I'.*?CLEAR ls_ae\.\s*\n\s*CONTINUE\.")
# ---- the download writes the column (22.12.2026: "why can't we add it when the user downloads sales data")
need('the change download does not write the COPY_FROM column next to the sales area keys', DL,
     r"IF p_chg = abap_true\.\s*\n\s*LOOP AT lt_fld INTO ls_f WHERE key = abap_true AND grp = lv_copyg\.\s*\n\s*"
     r"lv_copy = abap_true\.\s*\n\s*EXIT\.\s*\n\s*ENDLOOP\.\s*\n\s*ENDIF\.\s*\n.*?\n\s*IF lv_copy = abap_true\.\s*\n\s*"
     r"APPEND gc_copy TO lt_head\.")
# ---- 24.12.2026 (M4R): a new sales area needed a sales representative (ZR, a personnel number) the copy could not
# bring; the user had to type the headings KNVP-PARVW and KNVP-PARTNER into the file by hand - "when I download the
# template those fields are not coming". The change download writes the two columns, empty, before COPY_FROM.
need('the change download does not write partner function columns for a new sales area', DL,
     r"IF lv_copy = abap_true AND NOT line_exists\( lt_fld\[ grp = 'PART' \] \)\s*\n\s*"
     r"AND lcl_cat=>by_name\( lv_pvh \)-name IS NOT INITIAL\.\s*\n\s*lv_ppar = abap_true\.")
need('without a partner determination procedure the download has no partner function columns at all', DL,
     r"IF lv_npair = 0\.\s*\n\s*INSERT lv_pvh INTO lt_head INDEX lv_mpos\.\s*\n\s*"
     r"INSERT lcl_cat=>partner_name\( \) INTO lt_head INDEX lv_mpos \+ 1\.")
need('the empty pair of partner function headings is written without its two cells in every row - COPY_FROM shifts', DL,
     r"IF lv_ppar = abap_true AND lv_npair = 0\.\s*\n\s*APPEND `` TO ls_row-cells\.\s*\n\s*APPEND `` TO ls_row-cells\.\s*\n\s*ENDIF\.")
# ---- 24.12.2026 (3), M4R: "it is taking the partners which are there and while copying it is saying it's not
# created for 0803 ... we should have an option in the template to add all the partners which are mandatory,
# SP SH PY BP and ZR". One pair of columns per mandatory partner function of the customer's procedure.
CFG = open(os.path.join(P, '30_cat.abap'), encoding='utf-8').read()  # LCL_CFG=>MAND_ROLES
need('the mandatory partner functions are not read from the partner determination procedure of the account group '
     '(TKUPA, TPAER-PAPFL)', CFG,
     r"METHOD mand_roles\.(?:(?!ENDMETHOD).)*SELECT SINGLE pargr FROM tkupa WHERE ktokd = @lv_ktokd INTO @lv_pargr\."
     r"(?:(?!ENDMETHOD).)*FROM tpaer\s*\n\s*WHERE pargr = @lv_pargr AND papfl = @abap_true")
need('a customer without account group or procedure is given the mandatory functions of the customer before', CFG,
     r"METHOD mand_roles\.(?:(?!ENDMETHOD).)*CLEAR: lv_kunnr, lv_ktokd, lv_pargr\.(?:(?!ENDMETHOD).)*"
     r"IF sy-subrc <> 0 OR lv_ktokd IS INITIAL\.\s*\n\s*RETURN\.(?:(?!ENDMETHOD).)*"
     r"IF sy-subrc <> 0 OR lv_pargr IS INITIAL\.\s*\n\s*RETURN\.")
need('the download does not write a pair of columns per mandatory partner function (PARVW_nn, GPARN_nn) before '
     'COPY_FROM', DL,
     r"DO lv_npair TIMES\.\s*\n\s*DATA\(lv_mnn\) = \|\{ sy-index WIDTH = 2 ALIGN = RIGHT PAD = '0' \}\|\.\s*\n\s*"
     r"INSERT \|PARVW_\{ lv_mnn \}\| INTO lt_head INDEX lv_mpos\.\s*\n\s*"
     r"INSERT \|GPARN_\{ lv_mnn \}\| INTO lt_head INDEX lv_mpos \+ 1\.\s*\n\s*lv_mpos = lv_mpos \+ 2\.")
need('the pairs are not put in before COPY_FROM, the last heading', DL,
     r"APPEND gc_copy TO lt_head\..*?DATA\(lv_mpos\) = lines\( lt_head \)\.")
need('the partners of the mandatory functions are not read for the download', DL,
     r"IF lv_npair > 0 AND NOT line_exists\( lt_g\[ table_line = `PART` \] \)\.\s*\n\s*APPEND `PART` TO lt_g\.")
need('a row of the download does not get both cells of every pair - the columns after them (COPY_FROM) shift', DL,
     r"IF lv_ppar = abap_true AND lv_npair > 0\..*?DO lv_npair TIMES\..*?"
     r"APPEND lv_mfun TO ls_row-cells\.\s*\n\s*APPEND lv_mpno TO ls_row-cells\.\s*\n\s*ENDDO\.")
need('a pair of the download carries the function or the partner of the pair before', DL,
     r"CLEAR: lv_mfun, lv_mpno, lv_mkey, lv_mpre\.")
need('a row of the download carries the mandatory functions of the customer before', DL,
     r"CLEAR lt_mroles\.\s*\n\s*READ TABLE lt_mand INTO DATA\(ls_mand\) WITH KEY num = lv_n\.")
need('the partner of a mandatory function is taken from another sales area than the one of the row', DL,
     r"lv_mpre = \|\{ ls_slot-skey \}\\\|\{ lv_mrole \}\\\|\|\..*?"
     r"substring\( val = ls_mrec-key len = strlen\( lv_mpre \) \) = lv_mpre")
if DL.index('IF lv_ppar = abap_true AND lv_npair > 0.') > DL.index('APPEND lv_cfrom TO ls_row-cells.'):
    fail.append('the partner function cells come after COPY_FROM in the rows but before it in the heading')
SP = body('split_partners')
if re.search(r"IF gc_side <> 'V'\.\s*\n\s*RETURN\.", SP):
    fail.append('the customer program does not read the numbered partner columns its own download writes '
                '(SPLIT_PARTNERS returns for a customer)')
need('a row that names partner functions for the new sales area still gets the ones of the sales area copied from', CA,
     r"CLEAR lv_fpart\.\s*\n\s*LOOP AT cs_obj-ent INTO DATA\(ls_fe\) WHERE grp = 'PART'\.\s*\n\s*"
     r"IF strlen\( ls_fe-key \) > strlen\( lv_new \) \+ 1\s*\n\s*AND substring\( val = ls_fe-key len = strlen\( lv_new \) \+ 1 \) "
     r"= \|\{ lv_new \}\\\|\|\.\s*\n\s*lv_fpart = abap_true\..*?"
     r"INTO DATA\(ls_pr\)\.\s*\n\s*IF lv_fpart = abap_true\.\s*\n\s*EXIT\.")
need('the list does not say that the partner functions are the file\'s and none is copied', CA,
     r"WHEN lv_fpart = abap_true\s*\n\s*THEN \|Copied: \{ lv_nf \} field\(s\); texts are not copied\. \| &&\s*\n\s*"
     r"\|The partner functions of \{ lv_newx \} are the ones the file gives: none is copied\. \|")
if len(re.findall(r"CLEAR lv_fpart\.", CA)) < 2:
    fail.append('COPY_AREA keeps for the next row that the row before named its partner functions')
need('"Personnel master record ... does not exist" [F2 653] comes without what to do', body('hint'),
     r"WHEN is_ret-id = 'F2' AND is_ret-number = '653'\s*\n\s*THEN ` - SAP does not accept this personnel number as a partner")
need('"...: Plausibility check failed" [CVI_API 007] doubles every warning of the list', body('sap_msg'),
     r"IF is_ret-id = 'CVI_API' AND is_ret-number = '007' AND is_ret-type = 'W'\.\s*\n\s*RETURN\.")
need('the downloaded rows do not carry their own sales area in COPY_FROM, or carry the one of the row before', DL,
     r"IF lv_copy = abap_true\.\s*\n\s*DATA lv_cfrom TYPE string\.\s*\n\s*CLEAR lv_cfrom\.\s*\n\s*"
     r"IF ls_slot-skey IS NOT INITIAL\s*\n\s*AND lo_db->rec\( iv_grp = lv_copyg iv_num = lv_n iv_key = ls_slot-skey \) "
     r"IS BOUND\.\s*\n\s*lv_cfrom = replace\( val = ls_slot-skey sub = `\|` with = `/` occ = 0 \)\.\s*\n\s*ENDIF\.\s*\n"
     r"\s*APPEND lv_cfrom TO ls_row-cells\.")
if len(re.findall(r'APPEND gc_copy TO lt_head\.', DL)) != len(re.findall(r'APPEND lv_cfrom TO ls_row-cells\.', DL)):
    fail.append('the download writes the COPY_FROM heading without a cell in every row (or the other way round) - '
                'the columns after it would shift')
need('a sales area that is not there to copy from does not leave the record - a copy of nothing is posted', CA,
     r"IF mo_db->rec\( iv_grp = lv_ag iv_num = cs_obj-num iv_key = lv_ref \) IS NOT BOUND\..*?"
     r"iv_type = 'E'.*?cs_obj-err = abap_true\.\s*\n\s*CONTINUE\.\s*\n\s*ENDIF\.\s*\n\s*APPEND VALUE #\( new = lv_new")
need('a copied value overwrites what the row gives for the new sales area', CA,
     r"OR line_exists\( cs_obj-chg\[ grp = lv_ag key = lv_new fld-name = ls_f-name \] \)\.\s*\n\s*CONTINUE\.")
need('the deletion flag of the sales area copied from is copied', CA,
     r"IF ls_f-fld = 'LOEVM'")
need('an empty field of the sales area copied from is sent', CA,
     r"ASSIGN lr_v->\* TO FIELD-SYMBOL\(<lv_v>\)\.\s*\n\s*IF <lv_v> IS INITIAL\.\s*\n\s*CONTINUE\.")
need('the partner functions are not copied - SAP refuses a new sales area without its mandatory ones', CA,
     r"APPEND VALUE #\( grp = 'PART' key = lv_pk task = gc_ins row = ls_r-row \) TO cs_obj-ent\.")
need('partner functions of another sales area than the one copied from are copied', CA,
     r"IF substring\( val = ls_pr-key len = strlen\( lv_ref \) \+ 1 \) <> \|\{ lv_ref \}\\\|\|\.\s*\n\s*CONTINUE\.")
need('a partner function the file names for the new sales area is replaced by the copied one', CA,
     r"IF line_exists\( cs_obj-ent\[ grp = 'PART' key = lv_pk \] \)\.\s*\n\s*CONTINUE\.")
need('two rows that copy the same new sales area copy it twice', CA,
     r"READ TABLE lt_done INTO DATA\(ls_done\) WITH KEY new = lv_new\.\s*\n\s*IF sy-subrc = 0\..*?"
     r"CLEAR ls_done\.\s*\n\s*CONTINUE\.")
PER_ROW = 'ls_fake, lt_part, lv_from, lv_ref, lv_new, lv_refx, lv_newx, lv_have, lv_nf, lv_np'
if len(re.findall(r'CLEAR: ' + re.escape(PER_ROW) + r'\.', CA)) < 2:
    fail.append('COPY_AREA does not clear what a row fills at the start and at the end of the pass - the sales area '
                'of one row would be copied in the next')
need('a new sales area / purchasing organisation without any data is sent to SAP empty', NV,
     r"LOOP AT cs_obj-ent INTO DATA\(ls_ae\) WHERE grp = lv_ag AND task = gc_ins\.\s*\n\s*"
     r"IF cs_obj-exists = abap_false OR line_exists\( cs_obj-chg\[ grp = lv_ag key = ls_ae-key \] \)\.\s*\n\s*"
     r"CONTINUE\.\s*\n\s*ENDIF\..*?iv_type = 'E'.*?cs_obj-err = abap_true\.")
# ---- a required field the file does not give (CCBJI, 22.12.2026: "system should tell this field is not
# selected" - for a new sales area, a new company code, any extension). Which fields are required is SAP's
# answer; the program says it as the column of the file.
SM, RF = body('sap_msg'), body('required_field')
need('a required field SAP misses is not looked for in its message (REQUIRED_FIELD)', RF,
     r"IF NOT \( \( is_ret-id = 'CVI_API' AND is_ret-number = '003' \)\s*\n\s*"
     r"OR \( is_ret-id = 'FSBP_GENERIC' AND is_ret-number = '008' \) \)\.\s*\n\s*RETURN\.")
need('the required field is taken without being a field the program has - a word of the message would do', RF,
     r"rs = lcl_cat=>by_name\( substring\( val = lv_m off = ls_m-offset len = ls_m-length \) \)\.\s*\n\s*"
     r"IF rs-name IS NOT INITIAL\.\s*\n\s*RETURN\.")
if not re.search(r"\n\s*CLEAR rs\.\s*$", RF):
    fail.append('REQUIRED_FIELD hands back the last field it tried when the message names none')
need('a required field missing from the file is not said as its column ("is not in the file - add the column")', SM,
     r"DATA\(ls_req\) = required_field\( is_ret \)\.\s*\n\s*IF ls_req-name IS NOT INITIAL AND NOT line_exists\( "
     r"is_obj-chg\[ fld-name = ls_req-name \] \)\..*?WHEN col_of\( ls_req-name \) = 0\s*\n\s*"
     r"AND NOT line_exists\( mt_empty\[ table_line = ls_req-name \] \)\s*\n\s*"
     r"THEN \|Required field \{ ls_req-name \} \(\{ ls_req-text \}\) is not in the file - add the column and "
     r"fill it\. \|\s*\n\s*ELSE \|Required field \{ ls_req-name \} \(\{ ls_req-text \}\) is empty - fill it\. \|")
need('the required-field line does not say that the new sales area / company code cannot be added without it', SM,
     r"LOOP AT is_obj-ent INTO DATA\(ls_re\) WHERE grp = lv_rg AND task = gc_ins\..*?"
     r"WHEN lv_rnew IS NOT INITIAL AND is_obj-exists = abap_true\s*\n\s*THEN \|\{ lcl_cat=>grp\( lv_rg \)-text \} "
     r"\{ lv_rnew \} is new for this record and cannot be added without it\. \|")
need('the required-field line drops SAP\'s own message', SM,
     r"cannot be added without it\. \| \) &&\s*\n\s*\|SAP: \{ is_ret-message \}\{ lv_no \}\| \)\.\s*\n\s*RETURN\.")

# ---- no COPY_FROM and no data for the new sales area (22.12.2026: "system should tell me which field I missed
# to add in Excel"): the record is not posted, and SAP's check alone is asked what the new one needs.
PR = body('probe')
need('a new sales area without data is refused without asking SAP which fields it needs (PROBE not called)', RUN,
     r"IF ls_o-err = abap_true AND ls_o-probe = abap_true\.\s*\n\s*"
     r"probe\( is_obj = ls_o iv_obj = lv_obj \)\.\s*\n\s*ENDIF\.\s*\n\s*IF ls_o-err = abap_true\.")
if len(re.findall(r'\bprobe\( is_obj', UL)) != 1:
    fail.append('PROBE is called from more than one place - it is for a record that is passed over, and only there')
need('SAP is asked for a record that has other errors as well, or for a new record - its values are not fit to be '
     'sent', NV,
     r"^\s*DATA\(lv_what\)[^\n]*\n(?:\s*\"[^\n]*\n)*\s*DATA\(lv_clean\) = xsdbool\( cs_obj-err = abap_false AND "
     r"cs_obj-exists = abap_true \)\.")
if len(re.findall(r"IF lv_clean = abap_true\.\s*\n\s*cs_obj-probe = abap_true\.\s*\n\s*ENDIF\.", NV)) < 2:
    fail.append('SAP is not asked for the required fields of a new company code as well as of a new sales area / '
                'purchasing organisation (22.12.2026: "same for other extension like company code")')
if re.search(r"cs_obj-probe = abap_true", NV.replace('IF lv_clean = abap_true.', '', 2)) and \
        len(re.findall(r"cs_obj-probe = abap_true", NV)) != len(re.findall(r"IF lv_clean = abap_true\.", NV)):
    fail.append('NEED_VALUES sets the probe without looking whether the record is clean')
need('PROBE does not ask SAP\'s check (VALIDATE_SINGLE)', PR,
     r"cl_md_bp_maintain=>validate_single\( EXPORTING i_data\s+= ls_ext\s*\n\s*IMPORTING et_return_map = lt_map \)\.")
if re.search(r'cl_md_bp_maintain=>maintain\b|BAPI_TRANSACTION_COMMIT|COMMIT WORK', PR):
    fail.append('PROBE posts - it may only ask SAP\'s check; the record has an error and is not to be saved')
if len(re.findall(r'\bdiscard\( \)\.', PR)) < 2:
    fail.append('PROBE does not discard what the check left in SAP\'s buffers on every way out (after the check and '
                'in CATCH) - it would come up at the next record\'s COMMIT')
need('PROBE swallows a check that could not be made', PR,
     r"CATCH cx_root INTO DATA\(lx\)\.\s*\n\s*discard\( \)\.\s*\n\s*mo_log->add\(.*?iv_type = 'W'.*?lx->get_text\( \)")
need('PROBE does not hand SAP\'s messages to SAP_MSG - the required fields are not said as columns', PR,
     r"LOOP AT lt_map INTO DATA\(ls_map\) WHERE type CA 'EAX'\.\s*\n\s*sap_msg\( is_obj\s+= is_obj")
need('PROBE keeps the request or the messages of the record before', PR,
     r"CLEAR: ls_ext, lv_guid, lt_map, lv_n\.")
need('"Mandatory partner role is missing" [CMD_API 100] comes without what to do', body('hint'),
     r"WHEN is_ret-id = 'CMD_API' AND is_ret-number = '100'\s*\n\s*THEN ` - a new sales area needs its mandatory "
     r"partner functions")

# ---- 23.12.2026 (M4R, first test of COPY_FROM, sales area 0801 -> 0803): "SAP: Office 2140 is not defined for
# sales area 0803 Z1 Z0 [F2 712]" and "Sales Group, Sales Office: Plausibility check failed [CVI_API 007]". Sales
# office, sales group and delivering plant hang on organisational units; "we need to have the feasibility to
# change in template".
CAT = open(os.path.join(P, '30_cat.abap'), encoding='utf-8').read()
AF = body('area_fit')
need('the fields that hang on an organisational unit are not named in one place (LCL_CAT=>ORG_FIELDS)', CAT,
     r"METHOD org_fields\.\s*\n\s*IF gc_side = 'C'\.\s*\n\s*rt = VALUE #\( \( `KNVV-VKBUR` \) \( `KNVV-VKGRP` \) "
     r"\( `KNVV-VWERK` \) \)\.")
need('the change download does not give the columns of sales office, sales group and delivering plant next to the '
     'sales area keys - the user cannot give the new ones', DL,
     r"IF gc_side = 'C' AND p_chg = abap_true AND line_exists\( lt_fld\[ key = abap_true grp = 'SALE' \] \)\.\s*\n\s*"
     r"LOOP AT lcl_cat=>org_fields\( \) INTO DATA\(lv_orgf\)\.\s*\n\s*DATA\(ls_orgf\) = lcl_cat=>by_name\( lv_orgf \)\."
     r"\s*\n\s*IF ls_orgf-name IS NOT INITIAL AND NOT line_exists\( lt_fld\[ name = ls_orgf-name \] \)\.\s*\n\s*"
     r"APPEND ls_orgf TO lt_fld\.")
if DL.find('LOOP AT lcl_cat=>org_fields( )') > DL.find('" ---- headings') > 0:
    fail.append('the download adds the three columns after the headings are built - they would not be in the file')
need('a copied value is not marked as copied - it cannot be told from one the file gives', CA,
     r"fld = ls_f new = lr_v\s*\n\s*copied = abap_true")
need('what was copied is not held against the new sales area (AREA_FIT not called after the fields are copied)', CA,
     r"lv_nf = lv_nf \+ 1\.\s*\n\s*ENDLOOP\.\s*\n(?:\s*\"[^\n]*\n)*\s*area_fit\( EXPORTING iv_row = ls_r-row "
     r"iv_new = lv_new iv_ref = lv_ref\s*\n\s*CHANGING  cs_obj = cs_obj \)\.")
need('AREA_FIT does not read what is assigned to the new sales area (TVKBZ, TVKWZ, TVBVK)', AF,
     r"SELECT vkbur FROM tvkbz\s*\n\s*WHERE vkorg = @lv_vkorg AND vtweg = @lv_vtweg AND spart = @lv_spart.*?"
     r"SELECT werks FROM tvkwz\s*\n\s*WHERE vkorg = @lv_vkorg AND vtweg = @lv_vtweg.*?"
     r"SELECT vkgrp FROM tvbvk WHERE vkbur = @lv_off")
need('AREA_FIT judges values the file gives - those are SAP\'s to judge; or it judges nothing', AF,
     r"LOOP AT cs_obj-chg INTO DATA\(ls_c\) WHERE grp = 'SALE' AND key = iv_new AND copied = abap_true\.")
need('a copied value that does not fit the new sales area does not stop the record', AF,
     r"IF lv_fits = abap_true\.\s*\n\s*CONTINUE\.\s*\n\s*ENDIF\..*?iv_type = 'E'.*?cs_obj-err = abap_true\.")
need('the line for a copied value that does not fit does not name the column and what is assigned', AF,
     r"\|Give the value for \{ lv_newx \} in column \{ ls_c-fld-name \} \(assigned: \{ lv_list \}\), or \{ gc_wipe \} "
     r"to leave it empty\|")
need('a copied sales group passes although the copied sales office does not fit the new sales area', AF,
     r"lv_fits = xsdbool\( lv_offok = abap_true AND line_exists\( lt_grp\[ table_line = CONV vkgrp\( lv_val \) \] \) \)\.")
need('AREA_FIT keeps the verdict or the list of the field before', AF,
     r"CLEAR: lv_fits, lv_list, lv_chk, lv_n\.")
need('a key longer than its field is put into the comparison with the table', AF,
     r"IF strlen\( lv_k1 \) > 4 OR strlen\( lv_k2 \) > 2 OR strlen\( lv_k3 \) > 2\.\s*\n\s*RETURN\.")
if re.search(r'^\s*(INSERT|UPDATE|MODIFY|DELETE)\s+(tvkbz|tvbvk|tvkwz)\b', AF, re.I | re.M):
    fail.append('AREA_FIT writes a customizing table')
need('"Office ... is not defined for sales area" [F2 712] comes without the column to correct', body('hint'),
     r"WHEN is_ret-id = 'F2' AND is_ret-number = '712'\s*\n\s*THEN ` - give a sales office that is assigned to this "
     r"sales area in column KNVV-VKBUR`")
# ---- 24.12.2026 (M4R, second test of COPY_FROM, customer 500000185, 0801/Z1/Z0 -> 0803/Z1/Z0): the copy was
# refused as a whole. The partner functions of 0801 name five other customers that are not created in 0803
# ("Customer 500000217 has not been created for sales area 0803 Z1 Z0" [F2 672]) and a personnel number without
# master record [F2 653]. And under each of them stood "... Plausibility check failed [CVI_API 007] - the sales
# group has to belong to the sales office": that message follows every refusal, whatever the field.
FC = body('fit_copied')
if not FC:
    fail.append('LCL_UL has no method FIT_COPIED - a copied partner function SAP does not take for the new sales '
                'area refuses the whole record')
if re.search(r"WHEN is_ret-id = 'CVI_API' AND is_ret-number = '007'", body('hint')):
    fail.append('"...: Plausibility check failed" [CVI_API 007] gets advice of its own - it follows every refusal, '
                'and the advice for sales group / sales office stood below refused partner functions')
need('"Customer ... has not been created for sales area" [F2 672] comes without what to do', body('hint'),
     r"WHEN is_ret-id = 'F2' AND is_ret-number = '672'\s*\n\s*THEN ` - a partner function names this customer")
need('a copied partner function is not marked as copied - one the file names itself would be left out as well', CA,
     r"grp = 'PART' key = lv_pk fld = ls_f new = lr_pv\s*\n\s*copied = abap_true")
need('the copied partner functions are not checked before the record is built and posted', RUN,
     r"CLEAR: lv_posted, lv_saved\.\s*\n(?:\s*\".*\n)*\s*fit_copied\( EXPORTING iv_obj = lv_obj CHANGING cs_obj = ls_o \)\."
     r".*?build\( EXPORTING is_obj = ls_o IMPORTING es_ext = ls_ext ev_guid = lv_guid \)\.")
need('FIT_COPIED works on a record without a copied partner function', FC,
     r"IF NOT line_exists\( cs_obj-chg\[ grp = 'PART' copied = abap_true \] \)\.\s*\n\s*RETURN\.")
need('FIT_COPIED judges partner functions the file names itself', FC,
     r"LOOP AT cs_obj-chg INTO DATA\(ls_c\) WHERE grp = 'PART' AND copied = abap_true\.")
need('FIT_COPIED takes the record away as its own partner, or judges a number too short to be told from another', FC,
     r"IF strlen\( lv_num \) < 4 OR lv_num = lv_own\.\s*\n\s*CONTINUE\.")
need('FIT_COPIED finds a partner number inside a longer number of a message', FC,
     r"FIND PCRE \|\(\?<!\[0-9\]\)0\*\{ lv_num \}\(\?!\[0-9\]\)\| IN ls_m-message\.")
need('FIT_COPIED leaves what its check put into SAP\'s buffers for the posting', FC,
     r"ENDTRY\.\s*\n(?:\s*\".*\n)*\s*discard\( \)\.\s*\n\s*IF lt_msg IS INITIAL\.\s*\n\s*EXIT\.")
need('FIT_COPIED asks the posting itself other than as a test run', FC,
     r"cl_md_bp_maintain=>maintain\( EXPORTING i_data\s+= lt_data\s*\n\s*i_test_run = abap_true")
if re.search(r"BAPI_TRANSACTION_COMMIT|COMMIT WORK", FC):
    fail.append('FIT_COPIED commits - it only asks')
need('a check of the copied partner functions that could not be made is not said', FC,
     r"CATCH cx_root INTO DATA\(lx\)\.\s*\n\s*discard\( \)\.\s*\n\s*mo_log->add\( iv_row = cs_obj-row iv_obj = iv_obj "
     r"iv_part = ls_pg-text iv_type = 'W'")
need('a partner function left out of the copy is not said on its row', FC,
     r"mo_log->add\( iv_row = ls_c-row iv_obj = iv_obj iv_part = ls_pg-text iv_field = lv_pn\s*\n\s*"
     r"iv_new = ls_c-newx iv_type = 'W'\s*\n\s*iv_msg = \|Partner function \{ lv_fn \} with partner \{ ls_c-newx \} "
     r"is NOT copied to \{ lv_area \}: \|")
need('a partner function left out of the copy is said without SAP\'s reason', FC,
     r"\|SAP: \{ ls_why-message \} \[\{ ls_why-id \} \{ ls_why-number \}\]\. \|")
need('a partner function left out keeps its entry or its values in what is posted', FC,
     r"DELETE cs_obj-chg WHERE grp = 'PART' AND key = lv_dk\.\s*\n\s*DELETE cs_obj-ent WHERE grp = 'PART' AND key = lv_dk\.")
need('FIT_COPIED keeps the reason, number or area of the entry before', FC,
     r"CLEAR: ls_why, lv_num, lv_hit, lv_area, lv_fn, lv_na, lt_seg\.")
need('FIT_COPIED keeps the request or the messages of the round before', FC,
     r"CLEAR: ls_ext, lv_guid, lt_map, lt_data, lt_ret, lt_msg, lt_drop\.")
need('"Mandatory partner role is missing" [CMD_API 100] does not point to the partner function that was left out',
     body('hint'), r"`\. A partner function that could not be copied is named in a line above`")

# no table of SAP is written for the copy: it goes the way of every other value
if re.search(r'^\s*(INSERT|UPDATE|MODIFY)\s+(knvv|knvp|lfm1|wyt3)\b', CA, re.I | re.M):
    fail.append('COPY_AREA writes a table directly - everything goes through the business partner interface')

if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
print('clean - a new sales area / purchasing organisation is created as the copy of one the record has (COPY_FROM): '
      'change only, never over an existing one, never from one that is not there, the row\'s own values stay, the '
      'partner functions come with it, one without any data is refused, and a required field the file does not give '
      'is said as its column')
