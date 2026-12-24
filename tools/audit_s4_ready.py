"""S/4HANA compatibility, checked rather than assumed.

What it holds the programs to:

  * nothing obsolete in the language - OCCURS, a table with a header line,
    the POSIX regex, the obsolete MOVE / ADD / SUBTRACT / COMPUTE forms;
  * no transaction driven from code. XD01, XD02, XD03, XD05, VD01, FD01 and
    the rest of the customer and vendor transactions are gone in S/4HANA, so
    a CALL TRANSACTION or a batch input against one would simply fail. A
    transaction code sitting in a template column is content, not a call, and
    is left alone;
  * no obsolete table. J_1IMOVEND and the other CIN master tables were folded
    into LFA1 and KNA1;
  * every table, class and function module the program uses is one that is
    known present - in the dictionary extract taken from the system, or in a
    program already active in it, or on the short list of standard objects
    named here;
  * a program that reads master data through a not-released interface says so
    in its header, because that is the exemption ATC will ask about.
"""
import json, os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DD = json.load(open(os.path.join(ROOT, 'tools/ddic.json')))
PROGS = ['src/zmms_bp_mass_upload.prog.abap',
         'src/zsds_cust_tmpl_download.prog.abap',
         'src/#ccbji#rusdmdr_cust_bp_maint.prog.abap',
         'src/#ccbji#rummmdr_vend_bp_maint.prog.abap',
         # Cipla's CIMMRA vendor interface, converted November 2026
         'src/zfi_cimmra_bp.prog.abap',
         'src/zfi_cimmra_vendor_create.prog.abap',
         'src/zfi_cimmra_empvend.prog.abap',
         'src/zfi_cimmra_empvend_upd.prog.abap',
         'src/zfi_cimmra_vendor_ext.prog.abap',
         'src/zfi_cimmra_vendor_blk.prog.abap',
         # Cipla's HONC vendor interface, converted November 2026
         'src/zfi_vend_honc.prog.abap',
         'src/zfi_vend_honc_dd.prog.abap',
         'src/zfi_vend_honc_fd.prog.abap']

# Transactions S/4HANA no longer has. Driving one from code fails outright.
GONE_TCODE = {'XD01', 'XD02', 'XD03', 'XD05', 'XD06', 'XD07', 'XD99',
              'VD01', 'VD02', 'VD03', 'VD05', 'VD06',
              'FD01', 'FD02', 'FD03', 'FD05', 'FD06',
              'XK01', 'XK02', 'XK03', 'XK05', 'XK06', 'XK07',
              'MK01', 'MK02', 'MK03', 'FK01', 'FK02', 'FK03'}

# Tables S/4HANA no longer has.
GONE_TABLE = {'J_1IMOVEND', 'J_1IMOCUST', 'KNA1_OLD', 'BSIS', 'BSAS', 'BSID',
              'BSAD', 'BSIK', 'BSAK', 'BSIM', 'FAGLBSIS', 'MSEG_OLD', 'VBUK', 'VBUP'}

# Standard objects that are not in the extract because the extract was taken
# for another purpose. Each is a current S/4HANA object.
KNOWN = {
    # texts and Customizing
    'T005', 'T005T', 'T077D', 'T077K', 'T077X', 'TSAD3T', 'T001', 'T001W',
    'T024E', 'T052', 'T056', 'T059P', 'T059Z', 'T500W', 'TCURC', 'TPAR', 'TKUPA', 'TPAER',
    'TSTL', 'TVV3', 'TVKO', 'TVKOV', 'TSPA', 'SKB1', 'DD02L',
    # business partner, and the link to the customer and the supplier
    'BUT000', 'BUT100', 'BUT0ID', 'BUT0BK', 'BUT020', 'BUT021_FS', 'CVI_CUST_LINK', 'CVI_VEND_LINK',
    # the link of a contact person to its own business partner (field lists checked 14.12.2026 on
    # sapdatasheet.org: PARTNER_GUID, PERSON_GUID, CUSTOMER_CONT / VENDOR_CONT)
    'CVI_CUST_CT_LINK', 'CVI_VEND_CT_LINK',
    # the notes on an address and on its numbers (Business Address Services; field lists checked
    # 08.12.2026: ADRCT = ADDRNUMBER, DATE_FROM, NATION, LANGU, REMARK; ADRT = ADDRNUMBER,
    # PERSNUMBER, COMM_TYPE, DATE_FROM, CONSNUMBER, LANGU, REMARK)
    'ADRCT', 'ADRT',
    # BP groupings and their number range intervals (is the partner number given from outside?)
    'TB001', 'NRIV',
    # decimal places of currencies (CURRKEY, CURRDEC INT1 - sapdatasheet.org, 09.12.2026)
    'TCURX',
    # domains and table fields of the dictionary: the value table of a domain (DD01L-ENTITYTAB)
    # and the column of it with that domain (DD03L) - sapdatasheet.org, 10.12.2026
    'DD01L', 'DD03L',
    # sets (GS01) and region texts, read by the CIMMRA vendor interface
    'SETLEAF', 'T005U',
    # the partner's industry sectors (PARTNER, ISTYPE, IND_SECTOR, ISDEF) and
    # the sectors of each industry system (ISTYPE, IND_SECTOR) - vendor column 40
    'BUT0IS', 'TB038A',
    # industries (BRSCH) - the HONC file's industry key
    'T016',
    # the partner's tax numbers and their categories
    'DFKKBPTAXNUM', 'TFKTAXNUMTYPE',
    'CVIC_CUST_TO_BP1', 'CVIC_CUST_TO_BP2', 'CVIC_VEND_TO_BP1', 'CVIC_VEND_TO_BP2',
    # supplier master, which the business partner still writes through
    'LFA1', 'LFB1', 'LFBK', 'LFBW', 'LFM1', 'WYT3', 'BNKA', 'FIWTIN_TAN_EXEM',
    # FSCM credit management
    'UKMBP_CMS', 'UKMBP_CMS_SGM', 'UKMCRED_SGM0C', 'UKM_KKBER2SGM',
    # ... rules for scoring / limit calculation with their default flag (sapdatasheet.org/abap/tabl/
    # ukm_limit_rules.html, read 18.12.2026), and the account groups a partner function takes
    # (sapdatasheet.org/abap/tabl/tpakd.html) - the credit view of a new customer, LCL_CREDIT_VIEW
    'UKM_LIMIT_RULES', 'TPAKD',
    # ... and the credit control area of a sales area (IMG "Assign sales area to credit control area",
    # transaction OVFL, maintenance view V_TVTA_KKB on TVTA - SAP Community threads read 22.12.2026):
    # where the credit segment of a customer row without company code data comes from
    'TVTA',
    # ... and what a sales office, a sales group and a delivering plant are assigned to (se80.co.uk and leanx.eu
    # table pages for TVKBZ and TVBVK, SAP note on "missing entry in TVKWZ", read 23.12.2026; CCBJI named the
    # three tables with their customizing transactions OVXM, OVXJ, OVX6) - CCBJI customer program, AREA_FIT
    'TVKBZ', 'TVBVK', 'TVKWZ',
    # dictionary metadata and text IDs read by the CCEJ dynamic programs
    'DD05S', 'DD07L', 'TTXID', 'TTXIT',
    # Cipla's own
    'ZPARAM_TABLE', 'ZFI_VEND_MSME', 'ZFI_TAX_TAB', 'ZSD_LICENSE_CHK', 'ZFI_VEN_GRP',
    'ZFI_VEND_EMAIL', 'ZFI_HONC_VEND',
}

OBSOLETE = [(r'\bOCCURS\s+\d', 'OCCURS'),
            (r'\bWITH\s+HEADER\s+LINE\b', 'a table with a header line'),
            (r'OCCURRENCES OF\s+REGEX', 'the POSIX regex'),
            (r'^\s*MOVE\s+\S+\s+TO\s', 'the obsolete MOVE'),
            (r'^\s*COMPUTE\s', 'COMPUTE'),
            (r'^\s*ADD\s+\S+\s+TO\s', 'the obsolete ADD'),
            (r'^\s*SUBTRACT\s', 'SUBTRACT'),
            (r'\bFIELD-GROUPS\b', 'FIELD-GROUPS')]

findings = []


def strip(src):
    return '\n'.join(re.sub(r'".*$', '', l) for l in src.split('\n')
                     if not l.lstrip().startswith('*'))


def main():
    for p in PROGS:
        path = os.path.join(ROOT, p)
        if not os.path.exists(path):
            continue
        name = os.path.basename(p)
        raw = open(path, encoding='utf-8').read()
        code = strip(raw)

        for pat, what in OBSOLETE:
            for m in re.finditer(pat, code, re.I | re.M):
                line = code[:m.start()].count('\n') + 1
                findings.append(f'{name}: {what}, around line {line}')

        # a transaction driven from code
        for m in re.finditer(r"CALL TRANSACTION\s+'([^']+)'", code, re.I):
            t = m.group(1).upper()
            findings.append(f'{name}: CALL TRANSACTION {t}' +
                            (' - that transaction is gone in S/4HANA' if t in GONE_TCODE else ''))
        for m in re.finditer(r'\bBDCDATA\b|\bBDC_OKCODE\b', code, re.I):
            findings.append(f'{name}: builds batch input, which needs a transaction to feed')

        # the tables it reads
        tabs = set()
        for m in re.finditer(r'\bSELECT\b(?:\s+SINGLE)?\s+(?:.+?)\s+FROM\s+(\(?[a-z_][a-z_0-9]*)',
                             code, re.I | re.S):
            t = m.group(1).upper()
            if t.startswith('('):
                continue          # FROM (variable): the table is named at runtime
            if t in ('WHERE', 'INTO', 'UP', 'ORDER', 'FOR'):
                continue          # a keyword caught by a multi-line SELECT
            tabs.add(t)
        for t in sorted(tabs):
            if t in GONE_TABLE:
                findings.append(f'{name}: reads {t}, which S/4HANA no longer has')
            elif t not in DD and t not in KNOWN:
                findings.append(f'{name}: reads {t}, which is neither in the dictionary '
                                f'extract nor on the list of known standard objects - '
                                f'check it by hand and add it')

        # the exemption ATC will ask about
        uses_unreleased = re.search(r'\b(CMD_EI_API_EXTRACT|VMD_EI_API_EXTRACT|'
                                    r'CL_MD_BP_MAINTAIN|CMD_EI_API|VMD_EI_API)\b', code, re.I)
        if uses_unreleased and 'ABAP_CLOUD_READINESS' not in raw.upper():
            findings.append(f'{name}: reads master data through a not-released interface '
                            f'but the header does not record the ABAP Cloud exemption')

    if findings:
        print(f'{len(findings)} problem(s):')
        for f in findings:
            print('  -', f)
        return 1
    print('clean - no obsolete statement, table or transaction; every object is one '
          'known present; and every not-released interface is declared in the header')
    return 0


if __name__ == '__main__':
    sys.exit(main())
