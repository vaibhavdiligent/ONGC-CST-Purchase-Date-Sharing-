"""Old LSMW files: every column is read as the LSMW meant it, or refused with the reason.

CCBJI users have files in the layout of their LSMW objects: row 1 holds the
LSMW source field names (KUNNR, NAME1, ORT01, BANKL_01, ZKZBLCREKBN ...).
This audit replays the heading logic of LCL_CAT=>RESOLVE - TABLE-FIELD, the
program's own aliases, a unique field name, the LSMW names
(tools/ccej/lsmw_names.json), the reasons and the screen-control columns -
for every column of every LSMW object in docs/ccej/CCEJ_Dynamic_Upload_Field_
Catalogue.xlsx (sheet "LSMW field to SAP", ORTEC LEO objects excluded) and
checks that

  - no column lands on another field than the one the LSMW posted it to;
  - a column that is not read is refused with a reason (never "not a field
    this program knows"), or ignored as screen control;
  - the generated name table is what gen_lsmw_names.py makes from the
    catalogue, and both programs carry it.

The program's field catalogue is built at runtime from the system; here it
is rebuilt from the dictionary extract (customer) and from the LSMW
catalogue itself (supplier, whose tables are not in the extract).

    python3 -I tools/ccej/audit_lsmw_headings.py
"""
import collections, json, os, re, sys
import openpyxl

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
D = json.load(open(os.path.join(ROOT, 'tools', 'ddic.json')))
L = json.load(open(os.path.join(ROOT, 'tools', 'ccej', 'lsmw_names.json'), encoding='utf-8'))
CAT = open(os.path.join(ROOT, 'tools', 'ccej', 'bp_maint', '30_cat.abap'), encoding='utf-8').read()
wb = openpyxl.load_workbook(os.path.join(ROOT, 'docs', 'ccej', 'CCEJ_Dynamic_Upload_Field_Catalogue.xlsx'),
                            read_only=True, data_only=True)
rows = list(wb['LSMW field to SAP'].iter_rows(values_only=True))
REC = [dict(zip(rows[0], r)) for r in rows[1:] if r and r[0]]
fail = []


def flds(t):
    return [r['f'] for r in sorted(D.get(t, []), key=lambda r: r['pos']) if not r['f'].startswith('.')]


ADRC = ['NAME1', 'NAME2', 'NAME3', 'NAME4', 'NAME_CO', 'SORT1', 'SORT2', 'TITLE', 'STREET', 'HOUSE_NUM1',
        'HOUSE_NUM2', 'STR_SUPPL1', 'STR_SUPPL2', 'STR_SUPPL3', 'LOCATION', 'BUILDING', 'FLOOR', 'ROOMNUMBER',
        'CITY1', 'CITY2', 'POST_CODE1', 'POST_CODE2', 'PO_BOX', 'COUNTRY', 'REGION', 'LANGU', 'TRANSPZONE',
        'TIME_ZONE', 'TAXJURCODE', 'DEFLT_COMM', 'EXTENSION1', 'EXTENSION2',
        'PO_BOX_LOC', 'PO_BOX_REG', 'PO_BOX_CTY', 'PO_BOX_NUM', 'POST_CODE3', 'HOME_CITY', 'DONT_USE_S',
        'DONT_USE_P', 'REGIOGROUP']
# Fields CCBJI took out of the programs (LCL_CAT=>RETIRED, 16.12.2026): read from the program itself.
_ret = re.search(r"METHOD retired\.(.*?)ENDMETHOD\.", CAT, re.S)
RETIRED = set(re.findall(r"`([A-Z0-9_/]+-[A-Z0-9_/]+)`", _ret.group(1))) if _ret else set()
if not RETIRED:
    fail.append('LCL_CAT=>RETIRED not found or empty - the fields taken out of the programs are read as offered')
NOTES = {'ADRC-REMARK': 'REMARK'}                       # the address notes (ADD_ADDR, from ADRCT)
# Fields named by TABLE-FIELD only (LCL_CAT: QUAL) - their field name alone means another field.
QUAL = {'ADR2-COUNTRY': 'COUNTRY', 'ADR2-FLGDEFAULT': 'FLGDEFAULT', 'ADR2-FLG_NOUSE': 'FLG_NOUSE',
        'ADR3-COUNTRY': 'COUNTRY', 'ADR3-FLGDEFAULT': 'FLGDEFAULT', 'ADR3-FLG_NOUSE': 'FLG_NOUSE',
        'ADR6-FLGDEFAULT': 'FLGDEFAULT', 'ADR6-FLG_NOUSE': 'FLG_NOUSE',
        'ADR2-REMARK': 'REMARK', 'ADR3-REMARK': 'REMARK', 'ADR6-REMARK': 'REMARK'}
# Keys that may be blank: their column need not be in the file (LCL_CAT=>KEY_OPTIONAL).
OPTKEY = {'KNB5-MABER', 'LFB5-MABER', 'WYT3-LTSNR', 'WYT3-WERKS', 'KNVP-PARZA', 'WYT3-PARZA'}
for _a in ADRC[-9:]:
    if f"( adrc = '{_a}'" not in CAT:
        fail.append(f'ADD_ADDR does not offer ADRC-{_a} - the XK01 general data object fills it')
for _n in QUAL:
    _t, _f = _n.split('-')
    if (f"db = '{_f}'" if _f != 'REMARK' else "iv_api = 'COMM_NOTES'") not in CAT:
        fail.append(f'ADD_COMM does not offer {_n} - XK02_ADD_COMM fills it')
if "iv_api = 'ADR_NOTES'" not in CAT:
    fail.append('ADD_ADDR does not offer ADRC-REMARK - BIG_XK01_VENGEN fills the address notes')
for _k in OPTKEY:
    if f'`{_k}`' not in CAT:
        fail.append(f'{_k} is not a key that may be left out of the file')
m = re.search(r"DATA\(lt_adrf\) = VALUE string_table\((.*?)\)\.\s*\n", CAT, re.S)
CENT_ADDR = set(re.findall(r'`(\w+)`', m.group(1))) if m else set()
if not {'ORT02', 'LZONE'} <= CENT_ADDR:
    fail.append('ADD_TABLE still offers KNA1 / LFA1-ORT02 or LZONE on the central data - they are the BP address')
GRPT = {'KNA1': 'CENT', 'LFA1': 'CENT', 'KNB1': 'COMP', 'LFB1': 'COMP', 'KNVV': 'SALE', 'LFM1': 'PURC',
        'KNVI': 'TAXI', 'KNVP': 'PART', 'WYT3': 'PART', 'KNVA': 'UNLD', 'KNBK': 'BANK', 'LFBK': 'BANK',
        'KNVK': 'CONT', 'KNB5': 'DUNN', 'LFB5': 'DUNN', 'KNBW': 'WTAX', 'LFBW': 'WTAX'}
KEYS = {'C': {'KNA1': 'KUNNR', 'KNB1': 'BUKRS', 'KNVV': 'VKORG VTWEG SPART', 'KNVI': 'ALAND TATYP',
              'KNVP': 'PARVW PARZA', 'KNVA': 'ABLAD', 'KNBK': 'BANKS BANKL BANKN', 'KNVK': 'PARNR',
              'KNB5': 'MABER', 'KNBW': 'WITHT'},
        'V': {'LFA1': 'LIFNR', 'LFB1': 'BUKRS', 'LFM1': 'EKORG', 'WYT3': 'LTSNR WERKS PARVW PARZA',
              'LFBK': 'BANKS BANKL BANKN', 'KNVK': 'PARNR', 'LFB5': 'MABER', 'LFBW': 'WITHT'}}


# A column an LSMW recording posted to a field is not a key. BIG_XK01_VENGEN fills LFA1-KUNNR
# ("Customer", the supplier's customer number) from its column KUNNR; the catalogue had it as
# "Key", so the column was ignored as "key of the customer" (CCBJI, 11.12.2026). The number of
# the other master record is a field here (LFA1-KUNNR, KNA1-LIFNR); only the organisational keys
# of the other side (the sales organisation in the supplier file of UPD_VEND) are keys without
# a field.
ORGKEYS = {'C': {'KUNNR', 'BUKRS', 'VKORG', 'VTWEG', 'SPART'}, 'V': {'LIFNR', 'BUKRS', 'EKORG'}}
OTHERNUM = {'C': ('LIFNR', 'KNA1-LIFNR'), 'V': ('KUNNR', 'LFA1-KUNNR')}
for _r in REC:
    _s = 'C' if _r['Side'] == 'Customer' else 'V'
    _n = (_r['LSMW field'] or '').strip().upper()
    if (_r['How resolved'] or '') == 'Key' and _n == OTHERNUM[_s][0]:
        fail.append(f"{_r['Side']} {_r['LSMW object']}: column {_n} is listed as a key - it is the field "
                    f"{OTHERNUM[_s][1]} of the general data, which the LSMW recording fills")
    if (_r['How resolved'] or '') == 'Key' and _n not in ORGKEYS['C'] | ORGKEYS['V']:
        fail.append(f"{_r['Side']} {_r['LSMW object']}: column {_n} is listed as a key and is none")
for _s in ('C', 'V'):
    _n, _t = OTHERNUM[_s]
    _used = any((_r['LSMW field'] or '').strip().upper() == _n and (_r['SAP table-field'] or '').strip() == _t
                for _r in REC if (_r['Side'] == 'Customer') == (_s == 'C'))
    if _used and (L[_s]['alias'].get(_n) != _t or _n in L[_s]['note'] or _n in L[_s]['skip']):
        fail.append(f'the LSMW column {_n} is not read as {_t} - the LSMW recording posted it there '
                    f'(tools/ccej/lsmw_names.json)')


def catalogue(side):
    """name -> fld, as LCL_CAT builds it (BP parts left out: asked after the others)."""
    P = {f'ADRC-{a}': a for a in ADRC}
    P.update({'ADR2-TEL_NUMBER': 'TEL_NUMBER', 'ADR2-MOB_NUMBER': 'TEL_NUMBER', 'ADR2-TEL_EXTENS': 'TEL_EXTENS',
              'ADR3-FAX_NUMBER': 'FAX_NUMBER', 'ADR3-FAX_EXTENS': 'FAX_EXTENS', 'ADR6-SMTP_ADDR': 'SMTP_ADDR'})
    P.update(QUAL)
    P.update(NOTES)
    for t, ks in KEYS[side].items():
        for k in ks.split():
            P[f'{t}-{k}'] = k
    if side == 'V':
        P['WYT3-PARTNER'] = 'PARTNER'
    if side == 'C':
        P['KNVP-PARTNER'] = 'PARTNER'
        # SAP DSD: the driver's transportation planning point (LCL_CAT=>ADD_DSD), 14.12.2026
        P['/DSD/RP_DRVTPLST-TPLST'] = 'TPLST'
        # SAP Credit Management: the risk class (LCL_CAT=>ADD_UKM), 14.12.2026
        P['UKMBP_CMS-RISK_CLASS'] = 'RISK_CLASS'
        # IS-JP invoice summary data (LCL_CAT=>ADD_ISJ), 14.12.2026: named by table and field only
        # (QUAL in the program) - the LSMW names reach them through the generated name table
        for _f in ('INVSUMROLE', 'INVSUMRECIP', 'INVSUMPAYER', 'PINRNR', 'MINRNR', 'BANKS', 'BANKK', 'VIRTACCTNR'):
            P[f'ISJPHIERARCHY-{_f}'] = f'ISJPHIERARCHY-{_f}'
        # Sales texts by their text ID (LCL_CAT=>ADD_TEXT, read from TTXID at run time): the IDs of
        # CCBJI's driver / dispatcher instructions, from BP > Customer: Texts (14.12.2026)
        for _t in ('Z910', 'Z911', 'Z918'):
            P[f'TEXT-KNVV-{_t}'] = f'TEXT-KNVV-{_t}'
        for t, api in (('KNA1', 'CMDS_EI_VMD_CENTRAL_DATA'), ('KNB1', 'CMDS_EI_COMPANY_DATA'),
                       ('KNVV', 'CMDS_EI_SALES_DATA')):
            a = set(flds(api))
            for f in flds(t):
                if f in a and f != 'MANDT' and not (t == 'KNA1' and f in CENT_ADDR):
                    P.setdefault(f'{t}-{f}', f)
    # what the LSMW objects post, where the API takes it (custom fields: data + flag)
    for r in REC:
        if (r['Side'] == 'Customer') != (side == 'C'):
            continue
        for p in (r['SAP table-field'] or '').split(','):
            p = p.strip()
            if '-' not in p:
                continue
            t, f = p.split('-', 1)
            if t not in KEYS[side] or (r['API route'] or '').startswith(('NO API', 'OPEN')):
                continue
            if t in ('KNA1', 'LFA1') and f in CENT_ADDR:
                continue
            if r['Custom field in API'] not in ('Standard field', 'In API (data + X flag)'):
                continue
            P.setdefault(p, f)
    for _n in RETIRED:
        P.pop(_n, None)
    return P


def own_alias(side):
    g, b, s = ('KNA1', 'KNB1', 'KNVV') if side == 'C' else ('LFA1', 'LFB1', 'LFM1')
    m = re.search(r"METHOD add_alias\.(.*?)ENDMETHOD\.", CAT, re.S)
    body = m.group(1).split('---- the column names of CCEJ')[0]
    A = {}
    for a, n in re.findall(r"\( alias = (.+?) name = (.+?) \)", body):
        k = 'KNBK' if side == 'C' else 'LFBK'
        fix = lambda x: x.replace('{ lv_g }', g).replace('{ lv_b }', b).replace('{ lv_s }', s) \
                         .replace('{ lv_k }', k).replace('{ gc_dsdtab }', '/DSD/RP_DRVTPLST') \
                         .replace('{ gc_ukmtab }', 'UKMBP_CMS').strip('`|')
        A[fix(a)] = fix(n)
    if side == 'C':
        A['KTONR'] = 'KNVP-PARTNER'
        A['KNVP-KUNN2'] = 'KNVP-PARTNER'
        A['KTONR2'] = 'KNVP-PARTNER'             # the new partner of UPD_KNVP / UPD_KNVP_3 (gc_newpar)
    else:
        A.update({'WYT3-LIFN2': 'WYT3-PARTNER', 'WYT3-GPARN': 'WYT3-PARTNER', 'GPARN': 'WYT3-PARTNER'})
    return A


def part_keys(name, side):
    """The key columns a field's part needs in the file (LCL_CAT=>KEY_NAMES)."""
    t = name.split('-', 1)[0]
    g = GRPT.get(t)
    if g in (None, 'CENT'):
        return []
    parent = {'PART': 'KNVV' if side == 'C' else 'LFM1', 'DUNN': 'KNB1' if side == 'C' else 'LFB1',
              'WTAX': 'KNB1' if side == 'C' else 'LFB1'}.get(g)
    ks = [f'{parent}-{k}' for k in KEYS[side][parent].split()] if parent else []
    if g in ('COMP', 'SALE', 'PURC') or parent or g in ('TAXI', 'UNLD', 'BANK', 'CONT'):
        ks += [f'{t}-{k}' for k in KEYS[side][t].split()]
    return ks


def resolve(h, P, A, side, have=None):
    """HAVE: the fields the file's other columns were read as - the key rule
    is applied only once they are known (MAP_COLS, second pass)."""
    h = h.upper().replace(' ', '')
    if side == 'C' and h == 'KTONR1':
        # the partner to be replaced of UPD_KNVP / UPD_KNVP_3: names the entry (LCL_UL=>MAP_COLS)
        return 'KNVP-PARTNER', 'replaced partner'
    if h in P:
        return h, 'field'
    if h in A and A[h] in P:
        return A[h], 'alias'
    hits = [n for n, f in P.items() if f == h and n not in QUAL] if '-' not in h else []
    if len(hits) == 1:
        return hits[0], 'name'
    la = L[side]['alias']
    lsmw = la[h] if '-' not in h and h not in A and h in la and la[h] in P else None
    if lsmw and not hits:
        return lsmw, 'lsmw'
    if len(hits) > 1:
        if have is None:
            return None, 'ambiguous ' + ', '.join(sorted(hits))
        # MAP_COLS: a field another column was read as is out; a key that may be blank needs no
        # column; of two keyed parts, the one the file has other fields of
        cand = [n for n in hits if n not in have]
        keyed = [n for n in cand if part_keys(n, side)
                 and all(k in have or k in OPTKEY for k in part_keys(n, side))]
        plain = [n for n in cand if not part_keys(n, side)]
        if len(keyed) > 1:
            def part(n):
                t = n.split('-')[0]
                g = GRPT.get(t)
                return t if g in ('TAXI', 'PART', 'UNLD', 'BANK', 'CONT', 'DUNN', 'WTAX') else \
                    {'PART': 'KNVV' if side == 'C' else 'LFM1'}.get(g, t)
            allk = {k for n in P for k in part_keys(n, side)} | {'KNA1-KUNNR', 'LFA1-LIFNR'}
            data = [n for n in keyed if any(o not in allk and o != n and part(o) == part(n) for o in have)]
            if len(data) == 1:
                keyed = data
        fit = keyed[0] if len(keyed) == 1 else plain[0] if not keyed and len(plain) == 1 else None
        if len(keyed) > 1:
            take = None
        elif not lsmw:
            take = fit
        else:
            take = lsmw if fit in (None, lsmw) else None
        if take:
            return take, 'keys'
        return None, 'ambiguous ' + ', '.join(sorted(hits))
    if h in la:
        return None, 'reason (field not maintained)'
    if h in L[side]['note']:
        if L[side]['note'][h] == 'OTHER':            # a key of the other master record: ignored, said
            return None, 'skip'
        return None, 'reason ' + L[side]['note'][h]
    if h in L[side]['skip']:
        return None, 'skip'
    return None, 'unknown'


def meant(r, side):
    tgt = (r['SAP table-field'] or '').strip()
    if (r['How resolved'] or '') == 'Key' or not tgt:
        return None
    parts = [p.strip() for p in tgt.split(',')]
    ok = set()
    for p in parts:
        if p.endswith('(mobile)'):
            p = 'ADR2-MOB_NUMBER'
        if '-' in p:
            t, f = p.split('-', 1)
            if t in ('KNA1', 'LFA1') and f in ('NAME1', 'NAME2', 'NAME3', 'NAME4', 'SORTL', 'STRAS', 'ORT01', 'ORT02',
                                               'PSTLZ', 'PSTL2', 'PFACH', 'REGIO', 'LAND1', 'SPRAS', 'LZONE',
                                               'TELF1', 'TELFX', 'ANRED'):
                p = {'SORTL': 'ADRC-SORT1', 'STRAS': 'ADRC-STREET', 'ORT01': 'ADRC-CITY1', 'ORT02': 'ADRC-CITY2',
                     'PSTLZ': 'ADRC-POST_CODE1', 'PSTL2': 'ADRC-POST_CODE2', 'PFACH': 'ADRC-PO_BOX',
                     'REGIO': 'ADRC-REGION', 'LAND1': 'ADRC-COUNTRY', 'SPRAS': 'ADRC-LANGU',
                     'LZONE': 'ADRC-TRANSPZONE', 'TELF1': 'ADR2-TEL_NUMBER', 'TELFX': 'ADR3-FAX_NUMBER',
                     'ANRED': 'ADRC-TITLE'}.get(f, 'ADRC-' + f)
            if p in ('ADRC-TEL_EXTENS', 'ADRC-FAX_EXTENS'):       # the address screen's extension fields
                p = ('ADR2-' if 'TEL' in p else 'ADR3-') + p.split('-')[1]
            if p == 'KNVP-KUNN2':
                p = 'KNVP-PARTNER'
            if p == 'WYT3-GPARN':
                p = 'WYT3-PARTNER'
            if p in ('ADRC-POSTCODE2', 'ADRC-POSTCODE2C'):         # the PO box postal code, by its screen names
                p = 'ADRC-POST_CODE2'
            ok.add(p)
    return ok


stat = collections.Counter()
for side, sname in (('C', 'Customer'), ('V', 'Vendor')):
    P, A = catalogue(side), own_alias(side)
    objs = collections.defaultdict(list)
    for r in REC:
        if r['Side'] == sname:
            objs[(r['LSMW project'], r['Subproject'], r['LSMW object'])].append(r)
    for key, rs in objs.items():
        if all((r['How resolved'] or '').startswith(('Dropped', 'Key')) or not r['SAP table-field'] for r in rs) \
           and any((r['How resolved'] or '').startswith('Dropped') for r in rs):
            continue                                   # an ORTEC LEO object: not in use
        # pass 1: what is clear on its own; pass 2: the names two tables have
        first = {}
        for r in rs:
            n = (r['LSMW field'] or '').strip()
            first[n] = resolve(n, P, A, side)
        have = {g for g, _ in first.values() if g}
        isjp = any(h.startswith('reason ISJP') for g, h in first.values() if not g)
        for r in rs:
            n = (r['LSMW field'] or '').strip()
            got, how = first[n]
            if not got and how.startswith('ambiguous'):
                got, how = resolve(n, P, A, side, have)
            want = meant(r, side)
            where = f"{sname} {r['LSMW object']}: column {n}"
            if got:
                mine = {w for w in (want or ()) if w.split('-')[0] in KEYS[side] or w.startswith('ADR')}
                if mine and got not in mine and not isjp:
                    fail.append(f'{where} is read as {got} - the LSMW posted it to {"/".join(sorted(want))}')
                stat[(side, 'read')] += 1
            elif how == 'unknown':
                fail.append(f'{where} is refused as "not a field this program knows" - give it a meaning or a reason')
            elif how.startswith('ambiguous'):
                # two parts fit the file's keys: the user names the column - said with the choices
                if want and not any(w in how for w in want):
                    fail.append(f'{where} is refused as {how}, which does not name what the LSMW meant')
                stat[(side, 'choose')] += 1
            else:
                stat[(side, how.split(' ')[0])] += 1

# the table in the programs is the one the generator makes
import importlib.util
spec = importlib.util.spec_from_file_location('gen', os.path.join(ROOT, 'tools', 'ccej', 'gen_bp_maint.py'))
gen = importlib.util.module_from_spec(spec)
spec.loader.exec_module(gen)
for side in ('C', 'V'):
    src = gen.source(side)
    for a, n in L[side]['alias'].items():
        if f'( alias = `{a}` name = `{n}` )' not in src:
            fail.append(f'{gen.SIDES[side]["PROGU"]} does not carry the LSMW name {a} -> {n}')
            break
# order in RESOLVE: a unique field name returns before the LSMW names are asked, and an LSMW name
# is taken on its own only where no field of the program has the name
_u = CAT.find('      IF lv_n = 1.\n        CLEAR et_alt.')
_l = CAT.find('READ TABLE mt_lsmw INTO DATA(ls_lm)')
if _u < 0 or _l < 0 or _u > _l or 'IF lv_lhit = abap_true AND lv_n = 0.' not in CAT:
    fail.append('RESOLVE does not take the LSMW names after a unique field name - a file that worked could change meaning')

UL = open(os.path.join(ROOT, 'tools', 'ccej', 'bp_maint', '60_ul.abap'), encoding='utf-8').read()
for what, text, pat in (
    ('the LSMW names are not loaded into the heading logic', CAT,
     r"IF line_exists\( mt_fld\[ name = ls_l-name \] \)\.\s*\n\s*INSERT ls_l INTO TABLE mt_lsmw\."),
    ('an LSMW name of the program\'s own alias list is overridden by the generated one', CAT,
     r"IF line_exists\( mt_alias\[ alias = ls_l-alias \] \)\.\s*\n\s*CONTINUE\."),
    ('an LSMW column that cannot be taken is refused without its reason', CAT,
     r"READ TABLE mt_lnote INTO DATA\(ls_ln\) WITH TABLE KEY name = lv_h\.\s*\n\s*IF sy-subrc = 0\.\s*\n"
     r".*?ENDIF\.\s*\n\s*ev_err = lsmw_text\( is_n = ls_ln iv_head = iv_head \)\."),
    ('a key of the other master record in the file is ignored without a word', CAT,
     r"IF ls_ln-code = `OTHER`\.\s*\n\s*ev_skip = abap_true\.\s*\n\s*ev_note = lsmw_text\("),
    ('a screen-control column of an LSMW recording stops the file', UL,
     r"IF lv_skip = abap_true\.\s*\n\s*mo_log->add\(.*?ignored.*?CONTINUE\."),
    ('a field name two tables have is not decided by the file\'s key columns', UL,
     r"WHEN lines\( lt_keyed \) = 1 THEN lt_keyed\[ 1 \]\s*\n\s*WHEN lt_keyed IS INITIAL AND lines\( lt_plain \) = 1 THEN lt_plain\[ 1 \]"),
    ('a field another column of the file was read as is still a candidate for a name two tables have', UL,
     r"LOOP AT ls_p-alt INTO DATA\(lv_alt\)\.\s*\n\s*IF col_of\( lv_alt \) > 0\.\s*\n\s*CONTINUE\."),
    ('of two keyed parts the one the file has other fields of is not taken', UL,
     r"IF lines\( lt_keyed \) > 1 AND lines\( lt_data \) = 1\.\s*\n\s*lt_keyed = lt_data\."),

    ('the LSMW meaning of a name is taken against the file\'s key columns - a guess', UL,
     r"WHEN lines\( lt_keyed \) > 1 THEN ``\s*\n\s*WHEN ls_p-lsmw IS INITIAL THEN lv_fit\s*\n\s*"
     r"WHEN lv_fit IS INITIAL OR lv_fit = ls_p-lsmw THEN ls_p-lsmw\s*\n\s*ELSE ``"),
    ('a name two keyed parts fit is taken anyway instead of asked for', UL,
     r"IF lv_take IS INITIAL\.\s*\n\s*mo_log->add\( iv_field = ls_p-head iv_type = 'E' iv_msg = ls_p-err \)\."),
    ('a column read through its LSMW meaning or the key rule is not said in the list', UL,
     r"IF lv_note IS NOT INITIAL\.\s*\n\s*mo_log->add\( iv_field = lv_hc iv_type = 'I' iv_msg = lv_note \)\."),
):
    if not re.search(pat, text, re.S):
        fail.append(what)

# ---- the partner replaced by another (UPD_KNVP / UPD_KNVP_3: KTONR1 -> KTONR2). The LSMW did it;
# until 11.12.2026 the columns were refused as "several entries in one row".
HEAD = open(os.path.join(ROOT, 'tools', 'ccej', 'bp_maint', '10_head.abap'), encoding='utf-8').read()
for what, text, pat in (
    ('the LSMW columns of a partner replacement have no name in the program', HEAD,
     r"gc_oldpar TYPE string VALUE 'KTONR1',\s*\n\s*gc_newpar TYPE string VALUE 'KTONR2',"),
    ('KTONR2, the new partner of UPD_KNVP, is not read as the partner of the entry', CAT,
     r"APPEND VALUE #\( alias = gc_newpar name = `KNVP-PARTNER` \) TO lt_a\."),
    ('KTONR1, the partner to be replaced, is not taken as the column that names the entry', UL,
     r"IF gc_side = 'C' AND to_upper\( lv_hc \) = gc_oldpar\s*\n\s*AND col_empty\( it_rows = it_rows "
     r"iv_idx = lv_i \) = abap_false\.\s*\n\s*mv_old = lv_i\."),
    ('the column of the replaced partner carries over from one file to the next', UL,
     r"CLEAR: mt_col, mv_act, mv_old, mt_empty\."),
    ('the entry of a partner replacement is not the one that has the old partner', UL,
     r"IF lv_oldp IS NOT INITIAL\.\s*\n\s*LOOP AT lt_pe INTO ls_pe\.\s*\n\s*IF alike\( iv_a = ls_pe-partner "
     r"iv_b = lv_oldp \) = abap_true\.\s*\n\s*rv = ls_pe-key\.\s*\n\s*RETURN\.\s*\n\s*ENDIF\.\s*\n\s*ENDLOOP\.\s*\n"
     r"\s*rv = \|\{ lv_pre \}\\\|\{ gc_nopar \}\|\.\s*\n\s*RETURN\."),
    ('a partner to be replaced that the record does not have falls to "function is new" - another entry is written',
     UL, r"rv = \|\{ lv_pre \}\\\|\{ gc_nopar \}\|\.\s*\n\s*RETURN\.\s*\n\s*ENDIF\.\s*\n\s*IF lt_pe IS INITIAL\."),
    ('a partner to be replaced that the record does not have is not reported', UL,
     r"IF lv_k CS gc_nopar\.\s*\n\s*mo_log->add\(.*?iv_type = 'E'.*?nothing to replace.*?cs_obj-err = abap_true\.\s*\n\s*CONTINUE\."),
    ('a row with a partner to be replaced and no new partner passes as done', UL,
     r"IF lv_newp IS INITIAL\.\s*\n\s*mo_log->add\(.*?iv_type = 'E'.*?gives no new.*?cs_obj-err = abap_true\.\s*\n\s*CONTINUE\."),
    ('values of a row whose partner to be replaced was not found are compared all the same', UL,
     r"IF lv_key CS gc_which OR lv_key CS gc_nopar\.\s*\n\s*CONTINUE\."),
    ('with a counter column in the file the partner to be replaced is not looked at', UL,
     r"AND \( col_of\( \|\{ lcl_cat=>grp\( 'PART' \)-tab \}-PARZA\| \) = 0 OR lv_repl = abap_true \)"),
):
    if not re.search(pat, text, re.S):
        fail.append(what)
for _n in ('KTONR1', 'KTONR2'):
    if _n in L['C']['note'] or _n in L['C']['alias']:
        fail.append(f'{_n} of UPD_KNVP is in the generated LSMW names - the upload reads it itself (gen_lsmw_names.py)')

# ---- 14.12.2026: lines 1 and 2 of one text in two columns (XD02_CCEJ_SD8: TXLINE_01 / TXLINE_02).
# Both are read as the dispatcher instructions; without the join they were two columns for one field.
for what, pat in (
    ('TXLINE_01 / TXLINE_02 are not joined into one text before the columns are read',
     r"join_lines\( CHANGING ct_head = lt_head ct_rows = lt_rows \)\.\s*\n\s*\n\s*\" ---- 0\. several partners"),
    ('line 2 of a text is not put after line 1 on a line of its own',
     r"IF condense\( lv_l2 \) <> ``\.\s*\n\s*lv_l1 = \|\{ lv_l1 \}\{ lv_nl \}\{ lv_l2 \}\|\."),
    ('the second line column stays in the file - two columns for one text',
     r"IF lv_j1 > 0\.\s*\n\s*MODIFY ct_head FROM lv_jb INDEX lv_j2\."),
    ('the lines of one row are carried over to the next row',
     r"CLEAR: lv_l1, lv_l2, lv_jt\.\s*\n\s*ENDLOOP\."),
):
    if not re.search(pat, UL, re.S):
        fail.append(what)
for _n, _t in (('LTEXT_11', 'TEXT-KNVV-Z911'), ('LTEXT_12', 'TEXT-KNVV-Z910'), ('LTEXT_14', 'TEXT-KNVV-Z918'),
               ('TXLINE_01', 'TEXT-KNVV-Z910'), ('TXLINE_02', 'TEXT-KNVV-Z910')):
    if L['C']['alias'].get(_n) != _t:
        fail.append(f'LSMW column {_n} is not read as {_t} (BP > Customer: Texts, 14.12.2026)')

if 'IF lcl_cat=>key_optional( ls_f-name ) = abap_true.\n          CONTINUE.' not in UL:
    fail.append('a key that may be blank still needs its column in the file')

if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
c = lambda s, k: stat[(s, k)]
print(f'clean - LSMW columns: customer {c("C", "read")} read as the LSMW meant, {c("C", "choose")} to be named '
      f'(two parts fit), {c("C", "reason")} refused with the reason, {c("C", "skip")} ignored as screen control; '
      f'supplier {c("V", "read")} / {c("V", "choose")} / {c("V", "reason")} / {c("V", "skip")}; none lands on '
      f'another field')
