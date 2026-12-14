"""The column names of CCEJ's LSMW objects, for the CCBJI upload programs.

    python3 -I tools/ccej/gen_lsmw_names.py

Reads docs/ccej/CCEJ_Dynamic_Upload_Field_Catalogue.xlsx (sheet "LSMW field
to SAP": every column of the 65 LSMW objects, traced through the LSMW
exports and recordings to its SAP field) and writes tools/ccej/lsmw_names.json,
which gen_bp_maint.py builds into the two programs:

  alias  LSMW column name -> TABLE-FIELD, where the name has one meaning
         on its side in every LSMW object that uses it. The program takes
         it only when the name is not a field of its own or a unique field
         name already - a file that worked keeps working as it did.
  note   LSMW column names the programs cannot take, each with the reason
         and what to do: several entries of one kind in one row (GPARN_01
         to _04, KTONR1 / KTONR2), a name with two meanings, ORTEC LEO (not
         in use), IS-JP invoice summary data (not in the API), texts whose
         text ID the LSMW recording does not show.
  skip   LSMW screen-control and dummy columns: they carried nothing into
         SAP in the LSMW either. Ignored with an information line, only
         when the name is no field of the program.
"""
import collections, json, os
import openpyxl

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
SRC = os.path.join(ROOT, 'docs', 'ccej', 'CCEJ_Dynamic_Upload_Field_Catalogue.xlsx')
OUT = os.path.join(ROOT, 'tools', 'ccej', 'lsmw_names.json')


# KNA1 / LFA1 names of the business partner's name and address: in S/4HANA
# they are the BP address (see LCL_CAT=>ADD_ALIAS) - one meaning, not two.
ADDR = {'NAME1': 'ADRC-NAME1', 'NAME2': 'ADRC-NAME2', 'NAME3': 'ADRC-NAME3', 'NAME4': 'ADRC-NAME4',
        'SORTL': 'ADRC-SORT1', 'STRAS': 'ADRC-STREET', 'ORT01': 'ADRC-CITY1', 'ORT02': 'ADRC-CITY2',
        'PSTLZ': 'ADRC-POST_CODE1', 'PSTL2': 'ADRC-POST_CODE2', 'PFACH': 'ADRC-PO_BOX', 'REGIO': 'ADRC-REGION',
        'LAND1': 'ADRC-COUNTRY', 'SPRAS': 'ADRC-LANGU', 'LZONE': 'ADRC-TRANSPZONE', 'TELF1': 'ADR2-TEL_NUMBER',
        'TELFX': 'ADR3-FAX_NUMBER', 'ANRED': 'ADRC-TITLE'}
SIDE_TABS = {'C': ('KNA1', 'KNB1', 'KNVV', 'KNVI', 'KNVP', 'KNVA', 'KNBK', 'KNVK', 'KNB5', 'KNBW', 'ADR',
                   'ISJPHIERARCHY'),
             'V': ('LFA1', 'LFB1', 'LFM1', 'WYT3', 'LFBK', 'KNVK', 'LFB5', 'LFBW', 'ADR')}
KEYNAMES = {'C': {'KUNNR', 'BUKRS', 'VKORG', 'VTWEG', 'SPART'}, 'V': {'LIFNR', 'BUKRS', 'EKORG'}}
# The names the programs already know themselves (LCL_CAT=>ADD_ALIAS): not repeated here.
# The partner to be replaced and the new one, of the customer objects UPD_KNVP / UPD_KNVP_3:
# one entry before and after, not "several entries in one row" - read by the upload itself
# (LCL_UL=>MAP_COLS, LCL_CAT=>ADD_ALIAS).
REPLACE = {'C': ('KTONR1', 'KTONR2'), 'V': ()}
# IS-JP invoice summary data (ISJPHIERARCHY, since 14.12.2026 a part of the customer program).
ISJ_BANK = ('BANKS', 'BANKL')
# Lines of one long text in columns of their own (XD02_CCEJ_SD8: TXLINE_01, TXLINE_02 - lines 1
# and 2 of the dispatcher instructions): the upload joins them into one cell (LCL_UL=>JOIN_LINES)
# before the columns are read - one text, not "several entries in one row".
JOIN = {'C': ('TXLINE_01', 'TXLINE_02'), 'V': ()}
OWN = {'POST', 'POST_CODE', 'SUPPL2', 'SUPPL3', 'TEL', 'FAX', 'MOB_NUMBER', 'ZTERM_B', 'ZTERMB',
       'ZTERM_V', 'ZTERMV', 'KTONR', 'KNA1_LOEVM', 'KNB1_LOEVM', 'LFA1_LOEVM', 'LFB1_LOEVM'}


def norm(tgt, key):
    """The one TABLE-FIELD an LSMW target stands for on this side."""
    parts = [p.strip() for p in tgt.split(',') if p.strip()]
    out = []
    for p in parts:
        if p.endswith('(mobile)'):
            p = 'ADR2-MOB_NUMBER'
        if '-' not in p:
            continue
        t, f = p.split('-', 1)
        if t in ('KNA1', 'LFA1') and f in ADDR:
            p = ADDR[f]
        elif p == 'KNVP-KUNN2':
            p = 'KNVP-PARTNER'
        elif p == 'WYT3-GPARN':
            p = 'WYT3-PARTNER'
        if p.startswith(SIDE_TABS[key]) and p not in out:
            out.append(p)
    adrc = [p for p in out if p.startswith('ADRC-')]
    return adrc[:1] or out


def main():
    wb = openpyxl.load_workbook(SRC, read_only=True, data_only=True)
    rows = list(wb['LSMW field to SAP'].iter_rows(values_only=True))
    head = rows[0]
    recs = [dict(zip(head, r)) for r in rows[1:] if r and r[0]]
    out = {}
    for side, key in (('Customer', 'C'), ('Vendor', 'V')):
        allr = [r for r in recs if r['Side'] == side]
        mine = [r for r in allr if (r['How resolved'] or '') != 'Key']
        means = collections.defaultdict(set)       # name -> TABLE-FIELDs
        note, skip = {}, set()
        # names of one object that lead to the same field: several entries in one row
        per_obj = collections.defaultdict(lambda: collections.defaultdict(set))
        for r in mine:
            n = (r['LSMW field'] or '').strip().upper()
            how = r['How resolved'] or ''
            tgt = (r['SAP table-field'] or '').strip()
            if not n:
                continue
            if how.startswith('Dropped'):
                note.setdefault(n, 'LEO')
            elif how.startswith('Not posted'):
                skip.add(n)
            elif how.startswith('OPEN') or not tgt:
                note.setdefault(n, 'OPEN')
            elif tgt.startswith('TEXT-'):
                # a long text by its text ID (TEXT-KNVV-Z911): the program's own text column
                means[n].add(tgt)
                if n not in JOIN[key]:
                    per_obj[(r['LSMW project'], r['Subproject'], r['LSMW object'])][tgt].add(n)
            elif tgt.startswith('TEXT'):
                note.setdefault(n, 'TEXT')
            elif tgt.startswith('ISJPHIERARCHY-') and n in ISJ_BANK:
                # the bank of the virtual account (ASG_VIR_ACC: BANKS, BANKL): the upload reads
                # these two itself where the file has the virtual account (LCL_UL=>ISJ_COLUMNS) -
                # in every other file they are the bank details'
                continue
            elif tgt.startswith('ISJP') and not tgt.startswith('ISJPHIERARCHY-'):
                note.setdefault(n, 'ISJP')
            else:
                ts = norm(tgt, key)
                if len(ts) > 1:
                    note[n] = 'TWO:' + ' / '.join(ts)
                elif ts:
                    means[n].add(ts[0])
                    per_obj[(r['LSMW project'], r['Subproject'], r['LSMW object'])][ts[0]].add(n)
        multi = {}
        for o, tf in per_obj.items():
            for t, ns in tf.items():
                if len(ns) > 1:
                    for n in ns:
                        multi[n] = t
        alias = {}
        for n, ts in means.items():
            if n in multi:
                note[n] = 'MULTI:' + multi[n]
                continue
            if len(ts) > 1:
                note[n] = 'TWO:' + ' / '.join(sorted(ts))
                continue
            note.pop(n, None)                  # a meaning in one object outweighs "LEO" in another
            t = next(iter(ts))
            if n in OWN or n in KEYNAMES[key]:
                continue                       # known to the programs already / a key column
            # The field's own name is kept too: where two tables have it (NAME1 of the
            # address and of the contact person), this says which one the LSMW meant.
            alias[n] = t
        for n in REPLACE[key]:
            note.pop(n, None)
            alias.pop(n, None)
        skip -= set(means) | set(note)
        # a key column of a recording that is no key here (the customer number in a
        # supplier file): no field is known for it
        for r in allr:
            n = (r['LSMW field'] or '').strip().upper()
            if (r['How resolved'] or '') == 'Key' and n not in KEYNAMES[key] and n not in means \
               and n not in note and n not in skip:
                # a key of the other master record (the sales organisation in a supplier file of
                # an LSMW object that changed supplier and customer): ignored there, with a word
                other = KEYNAMES['V' if key == 'C' else 'C']
                note[n] = 'OTHER' if n in other else 'OPEN'
        out[key] = dict(alias=dict(sorted(alias.items())), note=dict(sorted(note.items())), skip=sorted(skip))
    out['_source'] = ('Generated by tools/ccej/gen_lsmw_names.py from '
                      'docs/ccej/CCEJ_Dynamic_Upload_Field_Catalogue.xlsx - do not edit')
    json.dump(out, open(OUT, 'w', encoding='utf-8'), indent=1, ensure_ascii=False)
    for k in ('C', 'V'):
        print(k, {x: len(out[k][x]) for x in ('alias', 'note', 'skip')})


if __name__ == '__main__':
    main()
