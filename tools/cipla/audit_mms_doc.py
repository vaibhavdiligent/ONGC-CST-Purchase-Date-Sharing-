"""The MMS uploads create their doctors and employees as business partners.

ZSD_MMS_DOC_UPLD (doctors) and ZSD_MMS_SUCC_FACT_UPLD (SuccessFactors field
staff). QA 02.12.2026: "BP / customer not getting created". CMD_EI_API=>
MAINTAIN_BAPI, put in for XD01 / XD02 on 30.06.2026, does not create a
customer in S/4HANA; the doctor file was comma-separated and split at '|';
the SuccessFactors file has a 43rd column and values with '|'.

    python3 tools/cipla/audit_mms_doc.py
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
fail = []
SRC = ''
PROG = ''


def need(what, pat):
    if not re.search(pat, SRC, re.S):
        fail.append(f'{PROG}: {what}')


for PROG in ('zsd_mms_doc_upld', 'zsd_mms_succ_fact_upld'):
    RAW = open(os.path.join(ROOT, f'src/{PROG}.prog.abap'), encoding='utf-8').read()
    SRC = '\n'.join(re.sub(r'(?<![`|\'])\s"\s.*$', '', l) for l in RAW.split('\n')
                    if not l.lstrip().startswith(('*', '"')))
    PROG = PROG.upper()
    exec(open(os.path.join(os.path.dirname(os.path.abspath(__file__)), 'mms_doc_checks.py'),
              encoding='utf-8').read())


if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
print('clean - ZSD_MMS_DOC_UPLD and ZSD_MMS_SUCC_FACT_UPLD read their files column by column and create / '
      'change doctors and employees as business partners')
