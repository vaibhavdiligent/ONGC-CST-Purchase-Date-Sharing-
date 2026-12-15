"""A row sent to the BP API has to name its partner, and say so when it cannot.

Cipla, CRS, 15.12.2026 (ZBP_CREATE_SUPP = ZMMS_BP_MASS_UPLOAD, employee
creation template): every row ended with "Business partner GUID is blank"
(R11 119). Tab "Vendor creation for All CC" took every number in column 2
(LIFNR) for an existing vendor and sent a change. The employee vendors of
account group Z008 are new and carry their employee code as number, so
there was no vendor, no CVI_VEND_LINK row and no GUID.

A change (task U) names the partner by the GUID of CVI_VEND_LINK /
CVI_CUST_LINK. Three things follow, and each is checked here:

 1. POST refuses a change without GUID and partner number itself, with a
    message that names the record and the cure, and leaves (RETURN) before
    SAP is called - SAP's own message names neither.
 2. The creation tab of the supplier program decides between creation and
    change by whether the vendor EXISTS (VEND_EXISTS), never by whether
    column 2 is filled.
 3. A number that is no vendor yet is created with that number only where
    the number range is external (GRP_EXTERNAL / KTOKK_EXTERNAL), the
    number is handed to HEADER (IV_BPARTNER), and a business partner that
    already has the number stops the row (BP_EXISTS).
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
V = 'src/zmms_bp_mass_upload.prog.abap'
C = 'src/zsds_cust_tmpl_download.prog.abap'


def code(path):
    raw = open(os.path.join(ROOT, path), encoding='utf-8').read()
    out = []
    for line in raw.split('\n'):
        if line.startswith('*'):
            continue
        out.append(re.sub(r'(?<![|`\'\w])"[^\n]*', '', line))
    return '\n'.join(out)


def method(src, cls, name):
    m = re.search(r'CLASS\s+%s\s+IMPLEMENTATION\..*?\n\s*METHOD\s+%s\s*\.(.*?)\n\s*ENDMETHOD\s*\.'
                  % (cls, re.escape(name)), src, re.S)
    return m.group(1) if m else None


bad = []

# ---- 1. POST refuses a change that names no partner ---------------------
for path, cls, link in ((V, 'lcl_cvis', 'CVI_VEND_LINK'), (C, 'lcl_cvis', 'CVI_CUST_LINK')):
    src = code(path)
    body = method(src, cls, 'post')
    prog = os.path.basename(path)
    if body is None:
        bad.append(f'{prog}: {cls}=>post not found - this check reads nothing')
        continue
    first = re.search(r'cl_md_bp_maintain\s*=>', body)
    head = body[:first.start()] if first else body
    g = re.search(r'IF\s+is_data-partner-header-object_task\s*=\s*gc_u\s+'
                  r'AND\s+is_data-partner-header-object_instance-bpartnerguid\s+IS\s+INITIAL\s+'
                  r'AND\s+is_data-partner-header-object_instance-bpartner\s+IS\s+INITIAL\s*\.'
                  r'(.*?)\n\s*ENDIF\s*\.', head, re.S)
    if not g:
        bad.append(f'{prog}: {cls}=>post sends a change without partner GUID on to SAP - the row '
                   f'ends with "Business partner GUID is blank" (R11 119), which names neither the '
                   f'record nor the cure. Refuse it before CL_MD_BP_MAINTAIN is called')
        continue
    blk = g.group(1)
    if 'mo_log->add(' not in blk or link not in blk or "'E'" not in blk:
        bad.append(f'{prog}: {cls}=>post - the change without partner GUID is not reported as an '
                   f'error that names {link}')
    if not re.search(r'\bRETURN\s*\.', blk) or not re.search(r'=\s*abap_false\s*\.', blk):
        bad.append(f'{prog}: {cls}=>post - the change without partner GUID does not leave the '
                   f'record (result abap_false, RETURN): it goes on to SAP')

# ---- 2. + 3. the creation tab of the supplier program -------------------
src = code(V)
run = method(src, 'lcl_h_create', 'lif_h~run')
if run is None:
    bad.append('zmms_bp_mass_upload.prog.abap: lcl_h_create=>lif_h~run not found - this check reads nothing')
else:
    h = re.search(r'header\(\s*EXPORTING(.*?)CHANGING', run, re.S)
    if not h:
        bad.append('zmms_bp_mass_upload.prog.abap: creation tab - call of HEADER not found')
    else:
        call = h.group(1)
        t = re.search(r'iv_task\s*=\s*COND\s+#\(\s*WHEN(.*?)THEN\s+gc_i', call, re.S)
        if not t or 'lv_newext = abap_true' not in t.group(1):
            bad.append('zmms_bp_mass_upload.prog.abap: creation tab - the task is decided by whether '
                       'column 2 (LIFNR) is filled. A number that is no vendor yet is then sent as a '
                       'change and SAP answers "Business partner GUID is blank" (R11 119)')
        if not re.search(r'iv_bpartner\s*=\s*lv_newbp', call):
            bad.append('zmms_bp_mass_upload.prog.abap: creation tab - the number of the new vendor is '
                       'not handed to HEADER (IV_BPARTNER): the partner would be numbered by SAP')
    g = re.search(r'IF\s+lv_bad\s*=\s*abap_false\s+AND\s+lv_lifnr\s+IS\s+NOT\s+INITIAL\s+'
                  r'AND\s+mo_cfg->vend_exists\([^\n]*?\)\s*=\s*abap_false\s*\.(.*?)'
                  r'\n      ENDIF\s*\.', run, re.S)
    if not g:
        bad.append('zmms_bp_mass_upload.prog.abap: creation tab - a number in column 2 is never '
                   'checked against the vendors that exist (VEND_EXISTS)')
    else:
        blk = g.group(1)
        if not re.search(r'IF\s+mo_cfg->bp_exists\(', blk):
            bad.append('zmms_bp_mass_upload.prog.abap: creation tab - a new vendor is created with a '
                       'number a business partner already has (BP_EXISTS not asked)')
        if 'grp_external(' not in blk or 'ktokk_external(' not in blk \
           or not re.search(r"ELSEIF\s+lv_gext\s*=\s*'X'\s+OR\s+lv_kext\s*=\s*abap_true\s*\.", blk):
            bad.append('zmms_bp_mass_upload.prog.abap: creation tab - a new vendor is created with the '
                       'number of the file without asking whether the number range is external '
                       '(GRP_EXTERNAL / KTOKK_EXTERNAL)')
        tail = blk.split('ELSE.')[-1]
        if 'lv_bad = abap_true' not in tail or 'mo_log->add(' not in tail:
            bad.append('zmms_bp_mass_upload.prog.abap: creation tab - a number that cannot be used '
                       'for a new vendor does not stop the row with an error')
    if not re.search(r'CLEAR:\s*lv_newext,\s*lv_newbp\s*\.', run):
        bad.append('zmms_bp_mass_upload.prog.abap: creation tab - LV_NEWEXT / LV_NEWBP are not cleared '
                   'for each row: the number of one row would carry over to the next')
    if not re.search(r'IF\s+lv_ok\s*=\s*abap_true\s+AND\s+\(\s*lv_lifnr\s+IS\s+INITIAL\s+OR\s+'
                     r'lv_newext\s*=\s*abap_true\s*\)', run):
        bad.append('zmms_bp_mass_upload.prog.abap: creation tab - a vendor created with the number of '
                   'the file is not read back after the save (VEND_BY_GUID)')

hd = method(src, 'lcl_base', 'header')
if hd is None:
    bad.append('zmms_bp_mass_upload.prog.abap: lcl_base=>header not found - this check reads nothing')
elif not re.search(r'IF\s+iv_task\s*=\s*gc_i\s+AND\s+iv_bpartner\s+IS\s+NOT\s+INITIAL\s*\.\s*'
                   r'cs_data-partner-header-object_instance-bpartner\s*=\s*iv_bpartner\s*\.', hd):
    bad.append('zmms_bp_mass_upload.prog.abap: HEADER does not put the number of a new partner into '
               'the request (OBJECT_INSTANCE-BPARTNER), or puts it there for a change too')

for name, need in (('grp_external', ("'BU_PARTNER'", 'tb001', 'CATCH')),
                   ('ktokk_external', ("'KREDITOR'", 't077k', 'sy-subrc'))):
    b = method(src, 'lcl_cfg', name)
    if b is None:
        bad.append(f'zmms_bp_mass_upload.prog.abap: lcl_cfg=>{name} is missing')
    else:
        for n in need:
            if n not in b:
                bad.append(f'zmms_bp_mass_upload.prog.abap: lcl_cfg=>{name} does not read {n}')

print('\n'.join(bad) if bad else
      'clean - a change without partner GUID is refused with its reason, and the creation tab '
      'decides by whether the vendor exists')
sys.exit(1 if bad else 0)
