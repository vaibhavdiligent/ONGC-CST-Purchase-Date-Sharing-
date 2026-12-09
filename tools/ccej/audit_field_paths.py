"""Every field the CCBJI customer program can offer has a place in the API.

The program is dynamic: its field catalogue is the fields of a master table
that are also components of the API's DATA structure, and the upload writes
each one by name - DATA-<field> with its flag DATAX-<field> - into the line
the part's path leads to. This walks the dictionary extract (tools/ddic.json)
the way the program does and checks, for the customer side:

  - every catalogue field of every part: DATA-<field> and DATAX-<field> exist
    at the path the upload writes to, with TASK and the DATA_KEY fields;
  - the paths LCL_CAT=>API_PATH names are the ones checked here;
  - every fixed path the upload uses: header, address, communication on the
    customer and on the business partner, texts, roles, the partner's bank
    details, tax numbers, name, search terms and title.

  - the business partner's own parts: every component of the API's central
    data is paired with the BUT000 field of the same data element exactly as
    expected, with its value and change flag; the identification number map
    of ADD_BP_ID names fields of BUT0ID and components of the API.

The supplier structures are not in the extract; they mirror the customer's,
and the program reads their fields from the real structure at runtime
(LCL_CAT=>PATH_COMPS) when a structure name gives nothing.

    python3 tools/ccej/audit_field_paths.py
"""
import json, os, re, sys
R=os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
D=json.load(open(os.path.join(R,'tools/ddic.json')))
CAT=open(os.path.join(R,'tools/ccej/bp_maint/30_cat.abap'),encoding='utf-8').read()
def rows(t): return sorted(D.get(t,[]),key=lambda x:x['pos'])
def kind(c): return {'S':'STRUCT','L':'TABLE','E':'elem','R':'ref'}.get(c['ct'],c['ct'] or 'flat')
def ref(c):  return c['prec'] or c['reft'] or c['roll']
def children(t,parent=None):
    rs=rows(t)
    if parent is None: return {c['f']:c for c in rs if str(c['depth'])=='0'}
    out={}; col=False
    for c in rs:
        if str(c['depth'])=='0': col=(c['f']==parent); continue
        if col and str(c['depth'])=='1': out[c['f']]=c
    return out
def line_of(tt):
    base = tt[:-2] if tt.endswith('_T') else tt
    for cand in (base+'_STR', base, tt):
        if cand in D: return cand
    return None
def walk(root,path):
    cur=root; pend=None
    for s in [x.upper() for x in path.split('-')]:
        if cur is None: return False,f"'{s}' below an elementary field",None
        cc=children(cur,pend) if pend else children(cur)
        if s not in cc: return False,f"'{s}' not a component of {cur}"+(f" (under {pend})" if pend else ""),None
        c=cc[s]; k=kind(c); r=ref(c); pend=None
        if k=='TABLE':
            ln=line_of(r)
            if ln is None: return False,f"line type of {r} missing from extract",None
            cur=ln
        elif k=='STRUCT':
            if r in D: cur=r
            else: pend=s
        else: cur=None
    return True,'ok',cur
def flds(t): return {c['f'] for c in rows(t) if not c['f'].startswith('.')}
ROOT='CVIS_EI_EXTERN'
groups=[ # grp, table, api data struct, path to the line/struct that holds TASK/DATA_KEY/DATA/DATAX, keys
 ('CENT','KNA1','CMDS_EI_VMD_CENTRAL_DATA','CUSTOMER-CENTRAL_DATA-CENTRAL',''),
 ('COMP','KNB1','CMDS_EI_COMPANY_DATA','CUSTOMER-COMPANY_DATA-COMPANY','BUKRS'),
 ('SALE','KNVV','CMDS_EI_SALES_DATA','CUSTOMER-SALES_DATA-SALES','VKORG VTWEG SPART'),
 ('TAXI','KNVI','CMDS_EI_TAX_IND_DATA','CUSTOMER-CENTRAL_DATA-TAX_IND-TAX_IND','ALAND TATYP'),
 ('UNLD','KNVA','CMDS_EI_LOADING_DATA','CUSTOMER-CENTRAL_DATA-LOADING-LOADING','ABLAD'),
 ('CONT','KNVK','CMDS_EI_CONTACTS_DATA','CUSTOMER-CENTRAL_DATA-CONTACT-CONTACTS','PARNR'),
 ('PART','KNVP','CMDS_EI_FUNCTIONS_DATA','CUSTOMER-SALES_DATA-SALES-FUNCTIONS-FUNCTIONS','PARVW PARZA'),
 ('DUNN','KNB5','CMDS_EI_DUNNING_DATA','CUSTOMER-COMPANY_DATA-COMPANY-DUNNING-DUNNING','MABER'),
 ('WTAX','KNBW','CMDS_EI_WTAX_DATA','CUSTOMER-COMPANY_DATA-COMPANY-WTAX_TYPE-WTAX_TYPE','WITHT'),
]
bad=0; tot=0
for g,tab,api,path,keys in groups:
    ok,msg,line=walk(ROOT,path)
    if not ok: print(f'FAIL {g}: path {path}: {msg}'); bad+=1; continue
    apif=flds(api)
    if tab in D:
        cat=sorted((flds(tab)&apif)-set(keys.split()))
    else:
        cat=sorted(apif)        # table not in the extract: every API field is checked instead
    miss=[]
    for f in cat:
        tot+=1
        for part in ('DATA','DATAX'):
            ok,msg,_=walk(ROOT,f'{path}-{part}-{f}')
            if not ok: miss.append(f'{part}-{f}: {msg}')
    for k in keys.split():
        ok,msg,_=walk(ROOT,f'{path}-DATA_KEY-{k}')
        if not ok: miss.append(f'DATA_KEY-{k}: {msg}')
    if keys:
        ok,msg,_=walk(ROOT,f'{path}-TASK')
        if not ok: miss.append('TASK: '+msg)
    if miss: print(f'FAIL {g} ({tab}, {len(cat)} fields, line {line}): {len(miss)} problem(s)')
    for m in miss[:12]: print('      ',m)
    bad+=len(miss)

# the paths LCL_CAT=>API_PATH gives must be the ones checked above
m=re.search(r"METHOD api_path\.(.*?)ENDMETHOD\.",CAT,re.S)
if not m:
    print('FAIL LCL_CAT has no API_PATH any more - update this audit'); bad+=1
else:
    for g,tab,api,path,keys in groups:
        tail=path.replace('CUSTOMER-','')
        tail=tail.replace('SALES_DATA-SALES','{ lv_area }')
        want='{ lv_root }-'+tail+'-DATA'
        if want not in m.group(1):
            print(f'FAIL {g}: LCL_CAT=>API_PATH does not name {want}'); bad+=1
# address / communication / texts / header / partner side
paths=['CUSTOMER-HEADER-OBJECT_TASK','CUSTOMER-HEADER-OBJECT_INSTANCE-KUNNR','CUSTOMER-CENTRAL_DATA-ADDRESS-TASK',
 'CUSTOMER-CENTRAL_DATA-CENTRAL-DATA-KTOKD','CUSTOMER-CENTRAL_DATA-CENTRAL-DATAX-KTOKD',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-PHONE-PHONE-CONTACT-TASK',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-PHONE-PHONE-CONTACT-DATA-TELEPHONE',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-PHONE-PHONE-CONTACT-DATAX-TELEPHONE',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-PHONE-PHONE-CONTACT-DATA-EXTENSION',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-PHONE-PHONE-CONTACT-DATA-R_3_USER',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-PHONE-PHONE-CONTACT-DATAX-R_3_USER',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-PHONE-PHONE-CONTACT-DATA-CONSNUMBER',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-PHONE-PHONE-CONTACT-DATAX-CONSNUMBER',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-PHONE-PHONE-CONTACT-DATA-STD_NO',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-PHONE-PHONE-CONTACT-DATAX-STD_NO',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-FAX-FAX-CONTACT-DATA-FAX',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-FAX-FAX-CONTACT-DATA-EXTENSION',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-SMTP-SMTP-CONTACT-DATA-E_MAIL',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-SMTP-SMTP-CONTACT-DATAX-E_MAIL',
 'CUSTOMER-CENTRAL_DATA-TEXT-TEXTS-TASK','CUSTOMER-CENTRAL_DATA-TEXT-TEXTS-DATA_KEY-TEXT_ID','CUSTOMER-CENTRAL_DATA-TEXT-TEXTS-DATA_KEY-LANGU',
 'CUSTOMER-COMPANY_DATA-COMPANY-TEXTS-TEXTS-DATA_KEY-TEXT_ID','CUSTOMER-SALES_DATA-SALES-TEXTS-TEXTS-DATA_KEY-TEXT_ID',
 'PARTNER-HEADER-OBJECT_TASK','PARTNER-HEADER-OBJECT_INSTANCE-BPARTNERGUID',
 'PARTNER-CENTRAL_DATA-COMMON-DATA-BP_CONTROL-CATEGORY','PARTNER-CENTRAL_DATA-COMMON-DATA-BP_CONTROL-GROUPING',
 'PARTNER-CENTRAL_DATA-ROLE-ROLES-TASK','PARTNER-CENTRAL_DATA-ROLE-ROLES-DATA_KEY',
 'PARTNER-CENTRAL_DATA-BANKDETAIL-BANKDETAILS-TASK','PARTNER-CENTRAL_DATA-BANKDETAIL-BANKDETAILS-DATA_KEY',
 'PARTNER-CENTRAL_DATA-TAXNUMBER-TAXNUMBERS-TASK','PARTNER-CENTRAL_DATA-TAXNUMBER-TAXNUMBERS-DATA_KEY-TAXTYPE',
 'PARTNER-CENTRAL_DATA-TAXNUMBER-TAXNUMBERS-DATA_KEY-TAXNUMBER','PARTNER-CENTRAL_DATA-TAXNUMBER-TAXNUMBERS-DATA_KEY-TAXNUMXL',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-TASK','PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-POSTAL-DATA-COUNTRY',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-PHONE-PHONE-CONTACT-DATA-TELEPHONE',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-PHONE-PHONE-CONTACT-DATA-R_3_USER',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-PHONE-PHONE-CONTACT-DATA-STD_NO',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-PHONE-PHONE-CONTACT-DATA-EXTENSION',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-FAX-FAX-CONTACT-DATA-FAX',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-SMTP-SMTP-CONTACT-DATA-E_MAIL',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-SMTP-SMTP-CONTACT-DATA-STD_NO',
 'PARTNER-HEADER-OBJECT_INSTANCE-BPARTNER',
 # the person a new contact person is (LCL_UL=>ADD_CONTACTS)
 'PARTNER-CENTRAL_DATA-COMMON-DATA-BP_PERSON-LASTNAME','PARTNER-CENTRAL_DATA-COMMON-DATAX-BP_PERSON-LASTNAME',
 'PARTNER-CENTRAL_DATA-COMMON-DATA-BP_PERSON-FIRSTNAME','PARTNER-CENTRAL_DATA-COMMON-DATAX-BP_PERSON-FIRSTNAME',
 # a change of the address goes to the partner's standard address (end of LCL_UL=>BUILD)
 'CUSTOMER-CENTRAL_DATA-ADDRESS-POSTAL-DATA','CUSTOMER-CENTRAL_DATA-ADDRESS-POSTAL-DATAX',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION','CUSTOMER-CENTRAL_DATA-ADDRESS-REMARK',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA_KEY-GUID','PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA_KEY-OPERATION',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-POSTAL-DATAX','PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-REMARK',
 # ... and what is moved there must have its place under the same name
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-PHONE-PHONE-CONTACT-TASK',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-PHONE-PHONE-CONTACT-DATA-CONSNUMBER',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-PHONE-PHONE-CONTACT-DATAX-TELEPHONE',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-PHONE-PHONE-CONTACT-DATAX-R_3_USER',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-FAX-FAX-CONTACT-DATA-CONSNUMBER',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-FAX-FAX-CONTACT-DATAX-FAX',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-SMTP-SMTP-CONTACT-TASK',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-SMTP-SMTP-CONTACT-DATA-CONSNUMBER',
 'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-COMMUNICATION-SMTP-SMTP-CONTACT-DATAX-E_MAIL',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-SMTP-SMTP-CONTACT-DATA-CONSNUMBER',
 'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-FAX-FAX-CONTACT-DATA-CONSNUMBER']
for o in ('NAME1','NAME2','NAME3','NAME4'):
    paths += [f'PARTNER-CENTRAL_DATA-COMMON-DATA-BP_ORGANIZATION-{o}', f'PARTNER-CENTRAL_DATA-COMMON-DATAX-BP_ORGANIZATION-{o}']
for o in ('SEARCHTERM1','SEARCHTERM2','TITLE_KEY'):
    paths += [f'PARTNER-CENTRAL_DATA-COMMON-DATA-BP_CENTRALDATA-{o}', f'PARTNER-CENTRAL_DATA-COMMON-DATAX-BP_CENTRALDATA-{o}']
for b in ('BANK_CTRY','BANK_KEY','BANK_ACCT','ACCOUNTHOLDER','CTRL_KEY','BANK_REF','COLL_AUTH'):
    paths += [f'PARTNER-CENTRAL_DATA-BANKDETAIL-BANKDETAILS-DATA-{b}', f'PARTNER-CENTRAL_DATA-BANKDETAIL-BANKDETAILS-DATAX-{b}']
# address fields
adr=[('NAME1','NAME'),('NAME2','NAME_2'),('NAME3','NAME_3'),('NAME4','NAME_4'),('NAME_CO','C_O_NAME'),('SORT1','SORT1'),('SORT2','SORT2'),('TITLE','TITLE'),('STREET','STREET'),('HOUSE_NUM1','HOUSE_NO'),('HOUSE_NUM2','HOUSE_NO2'),('STR_SUPPL1','STR_SUPPL1'),('STR_SUPPL2','STR_SUPPL2'),('STR_SUPPL3','STR_SUPPL3'),('LOCATION','LOCATION'),('BUILDING','BUILDING'),('FLOOR','FLOOR'),('ROOMNUMBER','ROOM_NO'),('CITY1','CITY'),('CITY2','DISTRICT'),('POST_CODE1','POSTL_COD1'),('POST_CODE2','POSTL_COD2'),('PO_BOX','PO_BOX'),('COUNTRY','COUNTRY'),('REGION','REGION'),('LANGU','LANGU'),('TRANSPZONE','TRANSPZONE'),('TIME_ZONE','TIME_ZONE'),('TAXJURCODE','TAXJURCODE'),('DEFLT_COMM','COMM_TYPE'),('EXTENSION1','EXTENS_1'),('EXTENSION2','EXTENS_2')]
adrc=flds('ADRC')
OWN={'NAME','NAME_2','NAME_3','NAME_4','SORT1','SORT2','TITLE'}   # fields of the partner itself, see BUILD
for a,api in adr:
    if a not in adrc: continue
    paths += [f'CUSTOMER-CENTRAL_DATA-ADDRESS-POSTAL-DATA-{api}', f'CUSTOMER-CENTRAL_DATA-ADDRESS-POSTAL-DATAX-{api}']
    if api not in OWN and api not in ('EXTENS_1','EXTENS_2'):
        paths += [f'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-POSTAL-DATA-{api}', f'PARTNER-CENTRAL_DATA-ADDRESS-ADDRESSES-DATA-POSTAL-DATAX-{api}']
# ---- the business partner's own parts (BUT000, BUT0ID, BUT100) --------
# The program pairs a component of the API's central data with the one field
# of BUT000 that has its data element. The same is done here with the
# dictionary extract and the published field list of BUT000: every pair must
# be the one expected, and every value and change flag must have its place.
BPT=json.load(open(os.path.join(R,'tools/ccej/bp_tables.json')))
UL=open(os.path.join(R,'tools/ccej/bp_maint/60_ul.abap'),encoding='utf-8').read()
ELSE={'NAME1','NAME2','NAME3','NAME4','SEARCHTERM1','SEARCHTERM2','TITLE_KEY','INDUSTRYSECTOR'}
m=re.search(r"DATA\(lt_else\) = VALUE string_table\((.*?)\)\.",CAT,re.S)
if not m or set(re.findall(r"`(\w+)`",m.group(1)))!=ELSE:
    print('FAIL ADD_BP_GEN: the fields left to the name and address columns are not the ones checked here'); bad+=1
WANT={ # API component -> BUT000 field
 'BP_CENTRALDATA':{'PARTNERTYPE':'BPKIND','AUTHORIZATIONGROUP':'AUGRP','PARTNERLANGUAGE':'BU_LANGU','DATAORIGINTYPE':'SOURCE',
   'CENTRALARCHIVINGFLAG':'XDELE','CENTRALBLOCK':'XBLCK','CONTACTALLOWANCE':'CONTACT','PARTNEREXTERNAL':'BPEXT',
   'TITLELETTER':'TITLE_LET','NOTRELEASED':'NOT_RELEASED','PRINT_MODE':'PRINT_MODE'},
 'BP_ORGANIZATION':{'LEGALFORM':'LEGAL_ENTY','FOUNDATIONDATE':'FOUND_DAT','LIQUIDATIONDATE':'LIQUID_DAT','LOC_NO_1':'LOCATION_1',
   'LOC_NO_2':'LOCATION_2','CHK_DIGIT':'LOCATION_3','LEGALORG':'LEGAL_ORG'},
 'BP_PERSON':{'FIRSTNAME':'NAME_FIRST','LASTNAME':'NAME_LAST','BIRTHNAME':'NAME_LAST2','MIDDLENAME':'NAMEMIDDLE','SECONDNAME':'NAME_LST2',
   'TITLE_ACA1':'TITLE_ACA1','TITLE_ACA2':'TITLE_ACA2','TITLE_SPPL':'TITLE_ROYL','PREFIX1':'PREFIX1','PREFIX2':'PREFIX2',
   'NICKNAME':'NICKNAME','INITIALS':'INITIALS','NAMEFORMAT':'NAMEFORMAT','NAMCOUNTRY':'NAMCOUNTRY','BIRTHPLACE':'BIRTHPL',
   'BIRTHDATE':'BIRTHDT','DEATHDATE':'DEATHDT','MARITALSTATUS':'MARST','CORRESPONDLANGUAGE':'LANGU_CORR','FULLNAME':'NAME1_TEXT',
   'EMPLOYER':'EMPLO','OCCUPATION':'JOBGR','NATIONALITY':'NATIO','COUNTRYORIGIN':'CNDSC'},
 'BP_GROUP':{'NAMEGROUP1':'NAME_GRP1','NAMEGROUP2':'NAME_GRP2','GROUPTYPE':'PARTGRPTYP'},
}
byroll={}
for c in BPT['BUT000']:
    if c['roll']!='MANDT': byroll.setdefault(c['roll'],[]).append(c['f'])
COMMON='PARTNER-CENTRAL_DATA-COMMON'
bpn=0; used=set()
for sub in ('BP_CENTRALDATA','BP_ORGANIZATION','BP_PERSON','BP_GROUP'):
    ok,msg,st=walk(ROOT,f'{COMMON}-DATA-{sub}')
    if not ok: print(f'FAIL BPGN: {COMMON}-DATA-{sub}: {msg}'); bad+=1; continue
    got={}
    for c in rows(st):
        if c['f'].startswith('.') or c['f'] in ELSE or not c['roll']: continue
        okx,_,_=walk(ROOT,f"{COMMON}-DATAX-{sub}-{c['f']}")
        hit=byroll.get(c['roll'],[])
        if not okx or len(hit)!=1 or hit[0] in used: continue
        used.add(hit[0]); got[c['f']]=hit[0]
        okd,msg,_=walk(ROOT,f"{COMMON}-DATA-{sub}-{c['f']}")
        if not okd: print(f"FAIL BPGN {sub}-{c['f']}: {msg}"); bad+=1
    if got!=WANT[sub]:
        d1={k:v for k,v in got.items() if WANT[sub].get(k)!=v}; d2={k:v for k,v in WANT[sub].items() if got.get(k)!=v}
        print(f'FAIL BPGN {sub}: paired by data element {d1}, expected {d2}'); bad+=1
    bpn+=len(got)
tot+=bpn
if not re.search(r"sub\( ir = lr_ext iv_path = \|PARTNER-CENTRAL_DATA-COMMON-DATA\{ lv_gsub \}-\{ ls_c-fld-api \}\| \)",UL) \
   or not re.search(r"sub\( ir = lr_ext iv_path = \|PARTNER-CENTRAL_DATA-COMMON-DATAX\{ lv_gsub \}-\{ ls_c-fld-api \}\| \)",UL):
    print('FAIL BPGN: BUILD does not write value and change flag to PARTNER-CENTRAL_DATA-COMMON-DATA / DATAX'); bad+=1
# identification numbers: the map of ADD_BP_ID, its table fields and its API components
m=re.search(r"METHOD add_bp_id\.(.*?)ENDMETHOD\.",CAT,re.S)
IDL='PARTNER-CENTRAL_DATA-IDENT_NUMBER-IDENT_NUMBERS'
idm=re.findall(r"\( db = '(\w+)'\s+api = '(\w+)'(\s+key = abap_true)? \)",m.group(1)) if m else []
if len(idm)!=8: print(f'FAIL BPID: ADD_BP_ID maps {len(idm)} fields, 8 expected'); bad+=1
t0id={c['f'] for c in BPT['BUT0ID']}
for db,api,key in idm:
    tot+=1
    if db not in t0id: print(f'FAIL BPID: {db} is not a field of BUT0ID'); bad+=1
    for part in (('DATA_KEY',) if key else ('DATA','DATAX')):
        ok,msg,_=walk(ROOT,f'{IDL}-{part}-{api}')
        if not ok: print(f'FAIL BPID {part}-{api}: {msg}'); bad+=1
paths += [f'{IDL}-TASK', f'{IDL}-DATA_KEY-IDENTIFICATIONCATEGORY', f'{IDL}-DATA_KEY-IDENTIFICATIONNUMBER']
for lit in (f'`{IDL}`','`PARTNER-CENTRAL_DATA-ROLE-ROLES`','`DATA_KEY-IDENTIFICATIONCATEGORY`','`DATA_KEY-IDENTIFICATIONNUMBER`'):
    if lit not in UL: print(f'FAIL BP_LINE does not use {lit}'); bad+=1
if 'RLTYP' not in {c['f'] for c in BPT['BUT100']}: print('FAIL BPRL: BUT100 has no RLTYP'); bad+=1
for g,keys in (('BPID','TYPE IDNUMBER'),('BPRL','RLTYP')):
    if CAT.count(f"grp = '{g}'")<2 or f"keys = '{keys}' numfld = 'PARTNER'" not in CAT:
        print(f'FAIL {g}: not a part of both programs with keys {keys}'); bad+=1

# ---- the address and communication fields added for the old LSMW files (07.12.2026): each API
# name ADD_ADDR / ADD_COMM carries must exist with its change flag, on the customer / supplier
# address and - for a new partner, whose address is copied by name - on the partner's address.
import re as _re
_i = CAT.find('PO box address and what else')
_j = CAT.find('DATA(lt_db) = ddic( \'ADRC\' ).', _i)
_adr = _re.findall(r"\( adrc = '(\w+)'\s+api = '(\w+)' \)", CAT[_i:_j]) if 0 < _i < _j else []
if len(_adr) < 9: print('FAIL ADD_ADDR: the PO box fields are not offered'); bad+=1
for _db,_api in _adr:
    for _x in ('DATA','DATAX'):
        paths.append(f'CUSTOMER-CENTRAL_DATA-ADDRESS-POSTAL-{_x}-{_api}')
        ok,msg,_=walk('BUS_EI_BUPA_ADDRESS',f'DATA-POSTAL-{_x}-{_api}')
        if not ok: print(f'FAIL partner address {_x}-{_api}: {msg}'); bad+=1
_m = _re.search(r"lt_ca = VALUE #\((.*?)\)\.", CAT, _re.S)
_ca = _re.findall(r"db = '(\w+)' api = '(\w+)'", _m.group(1)) if _m else []
if len(_ca) < 3: print('FAIL ADD_COMM: country / standard / do-not-use are not offered'); bad+=1
for _kind,_bp,_tab in (('PHONE-PHONE','BUS_EI_BUPA_TELEPHONE','ADR2'),('FAX-FAX','BUS_EI_BUPA_FAX','ADR3'),('SMTP-SMTP','BUS_EI_BUPA_SMTP','ADR6')):
    for _db,_api in _ca:
        if _tab=='ADR6' and _db=='COUNTRY': continue          # an e-mail address has no country
        if _tab in D and _db not in {c['f'] for c in D[_tab]}: print(f'FAIL {_tab} has no field {_db}'); bad+=1
        for _x in ('DATA','DATAX'):
            paths.append(f'CUSTOMER-CENTRAL_DATA-ADDRESS-COMMUNICATION-{_kind}-CONTACT-{_x}-{_api}')
        if _api!='STD_NO':
            ok,msg,_=walk(_bp,f'CONTACT-DATA-{_api}')
            if not ok: print(f'FAIL {_bp} CONTACT-DATA-{_api}: {msg}'); bad+=1

pb=0
for p in paths:
    ok,msg,_=walk(ROOT,p)
    if not ok: print('FAIL',p,'->',msg); pb+=1
# ---- the relationship of a new contact person ---------------------------
# CVIS_EI_EXTERN has the table PARTNER_RELATION; its line type (BURS_EI_EXTERN)
# is not in the dictionary extract. So the program must reach everything
# below it by name at run time, with a guard - never as a static component,
# which would be a syntax error on a release that names it otherwise.
pr=children(ROOT).get('PARTNER_RELATION')
if not pr or kind(pr)!='TABLE':
    print('FAIL CVIS_EI_EXTERN has no table PARTNER_RELATION in the extract'); pb+=1
ulc='\n'.join(l for l in UL.split('\n') if not l.lstrip().startswith('"'))
if re.search(r'partner_relation\b',ulc):
    print('FAIL 60_ul.abap names PARTNER_RELATION as a static component - its line type is not verified: '
          'reach it with SUB / PUT and a guard'); pb+=1
m=re.search(r'\n  METHOD add_contacts\.\n(.*?)\n  ENDMETHOD\.',UL,re.S)
if not m:
    print('FAIL LCL_UL has no ADD_CONTACTS any more - update this audit'); pb+=1
else:
    ac=m.group(1)
    if 'DATA(lr_rels) = sub( ir = lr_x iv_path = `PARTNER_RELATION` ).' not in ac or 'IF lr_rels IS BOUND.' not in ac:
        print('FAIL ADD_CONTACTS: the relationship table is not reached under a guard'); pb+=1
    for need in ('HEADER-OBJECT_INSTANCE-PARTNER1-BPARTNER','HEADER-OBJECT_INSTANCE-PARTNER2-BPARTNER',
                 'HEADER-OBJECT_INSTANCE-RELAT_CATEGORY','HEADER-OBJECT_TASK'):
        if f'OR sub( ir = lr_rel iv_path = `{need}` ) IS NOT BOUND' not in ac:
            print(f'FAIL ADD_CONTACTS: {need} of the relationship is filled without asking whether this release has it'); pb+=1
    # every path written below the person / the organisation must be one of the checked ones
    for p in re.findall(r'put\( ir = lr_[px] iv_path = `([A-Z0-9_-]+)`',ac):
        ok,msg,_=walk(ROOT,p)
        if not ok: print('FAIL ADD_CONTACTS',p,'->',msg); pb+=1
if bad or pb:
    print(f'{bad+pb} problem(s)')
    sys.exit(1)
print(f'clean - {tot} catalogue fields of 12 parts ({bpn} of them general data of the business partner, paired with BUT000 '
      f'by data element) and {len(paths)} fixed paths of the upload exist in the API structures')
