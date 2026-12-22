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
    new sales area / company code cannot be added without it.

    python3 tools/ccej/audit_copy_area.py
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
P = os.path.join(ROOT, 'tools', 'ccej', 'bp_maint')
HEAD = open(os.path.join(P, '10_head.abap'), encoding='utf-8').read()
UL = open(os.path.join(P, '60_ul.abap'), encoding='utf-8').read()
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
need('a sales area copied from itself is not refused', CA,
     r"IF lv_ref = lv_new\.\s*\n\s*mo_log->add\(.*?iv_type = 'E'.*?cs_obj-err = abap_true\.\s*\n\s*CONTINUE\.")
need('a sales area the record has already is copied over', CA,
     r"IF ls_ae-task <> gc_ins\.\s*\n\s*mo_log->add\(.*?iv_type = 'W'.*?CLEAR ls_ae\.\s*\n\s*CONTINUE\.")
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
