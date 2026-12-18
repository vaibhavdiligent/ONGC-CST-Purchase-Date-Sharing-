"""ZMMS_BP_MASS_UPLOAD after the MDM team's CRS test of 18.12.2026.

1. Tab "Block_Unblocked": a row is the vendor's block state, as XK05 showed
   it - a filled cell sets the block, an empty cell removes it. An empty cell
   used to mean "leave alone", so a file could set blocks but not remove one:
   every unblocking row ended as "No block indicator supplied - row skipped"
   (vendors 900003376 to 900003383). The customer program had the same fault
   in November 2026 (XD05).

2. Tab "Vendor creation for All CC": a new vendor with a number of its own
   gives that number to its business partner. It did so only where the
   program had read the grouping's number range as external; vendors 177269 /
   176497 / 178104 / 177732 got partners 161024 to 161027 and BP did not find
   the employee code.

    python3 tools/audit_vendor_block_state.py
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SRC = open(os.path.join(ROOT, 'src/zmms_bp_mass_upload.prog.abap'), encoding='utf-8').read()
bad = []


def cls(name):
    m = re.search(r'CLASS %s IMPLEMENTATION\.(.*?)\nENDCLASS\.' % name, SRC, re.S)
    return m.group(1) if m else ''


def need(what, pat, text):
    if not re.search(pat, text, re.S):
        bad.append(what)


B = cls('lcl_h_blk')
if not B:
    bad.append('LCL_H_BLK not found - this check reads nothing')
if 'No block indicator supplied - row skipped' in B:
    bad.append('a row with empty block cells is skipped - the file cannot unblock a vendor (CRS, 18.12.2026)')
need('the blocks the vendor has are not read - the row cannot be compared with them',
     r"SELECT SINGLE sperr, sperm, sperq FROM lfa1 WHERE lifnr = @lv_lifnr\s*\n\s*INTO \(@lv_cs, @lv_cm, @lv_cq\)\.", B)
for fld, cur, want in (('SPERR', 'lv_cs', 'lv_ws'), ('SPERM', 'lv_cm', 'lv_wm')):
    need(f'an empty {fld} cell does not remove the block the vendor has',
         r"IF %s <> xsdbool\( %s IS NOT INITIAL \)\.\s*\n\s*lcl_util=>set\( EXPORTING iv_comp = '%s' iv_value = COND string\( "
         r"WHEN %s = abap_true THEN \w+ ELSE gc_clear \)\s*\n\s*iv_force = abap_true" % (want, cur, fld, want), B)
need('an empty SPERQ cell does not remove the function block',
     r"IF lv_wq <> condense\( CONV string\( lv_cq \) \)\.\s*\n\s*lcl_util=>set\( EXPORTING iv_comp = 'SPERQ' iv_value = COND string\( "
     r"WHEN lv_wq IS NOT INITIAL THEN lv_wq ELSE gc_clear \)", B)
need('the company code block of the row is not removed by an empty cell',
     r"ELSEIF lv_ws1 <> xsdbool\( lv_cs1 IS NOT INITIAL \)\.(?:(?!ENDIF).)*ls_cc-task\s*= gc_u\.", B)
need('the purchasing organisation block of the row is not removed by an empty cell',
     r"ELSEIF lv_wm1 <> xsdbool\( lv_cm1 IS NOT INITIAL \)\.(?:(?!ENDIF).)*ls_po-task\s*= gc_u\.", B)
need('a block is asked for in a company code the vendor is not in - SAP is sent a company code with nothing but a block',
     r"IF lv_hasb = abap_false\.\s*\n\s*IF lv_ws1 = abap_true\.\s*\n\s*mo_log->add\(", B)
need('a row that changes nothing is posted, or passes without a word',
     r"IF lv_chg = 0\.\s*\n\s*mo_log->add\((?:(?!\)\.).)*Nothing to change(?:(?!ENDIF).)*CONTINUE\.", B)
need('what one row read of the vendor is carried over to the next row',
     r"CLEAR: lv_cs, lv_cm, lv_cq, lv_cs1, lv_cm1, lv_hasb, lv_hasm, lv_chg\.", B)
need('the block of a company code is read without its result being checked',
     r"FROM lfb1 WHERE lifnr = @lv_lifnr AND bukrs = @lv_bukrs INTO @lv_cs1\.\s*\n\s*IF sy-subrc = 0\.\s*\n\s*lv_hasb = abap_true\.", B)

C = cls('lcl_h_create')
need('the business partner of a new vendor with a number of its own does not take that number - vendor and '
     'partner under two numbers (CRS, 18.12.2026)',
     r"lv_newext = abap_true\.\s*\n\s*lv_gkind\s*= lv_gext\.(?:(?!mo_log->add).)*\n\s*lv_newbp = lv_lifnr\.", C)
if re.search(r"lv_newbp = COND #\( WHEN lv_gext = 'X'", C):
    bad.append('the partner takes the vendor\'s number only where the program read the number range as external')
need('a row SAP refuses for the partner\'s number does not say where that comes from',
     r"IF lv_ok = abap_false AND lv_newext = abap_true AND lv_gkind <> 'X'\.\s*\n\s*mo_log->add\(", C)
need('a vendor whose partner has another number is reported as plainly created',
     r"IF lv_bp IS NOT INITIAL AND lv_bp <> lv_new\.\s*\n\s*mo_log->add\((?:(?!\)\.).)*iv_ty = 'W'(?:(?!\)\.).)*ANOTHER number", C)
need('what was read of the grouping for one row is carried over to the next', r"DATA lv_gkind TYPE c LENGTH 1\.\s*\n\s*CLEAR lv_gkind\.", C)

if bad:
    print(f'{len(bad)} problem(s):')
    for b in bad:
        print('  -', b)
    sys.exit(1)
print('clean - a row of the block tab is the vendor\'s block state (empty removes), only differences are sent; a new '
      'vendor with its own number gives it to its business partner, and two numbers are said')
