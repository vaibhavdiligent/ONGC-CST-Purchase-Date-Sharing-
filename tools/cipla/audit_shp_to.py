"""ZSD_DOC_SHP_TO_CREATE (ZSD_MMS_SHP_CRT) creates a doctor's ship-to through its business partner.

CRP / CRQ, ticket 1006 (06.12.2026): every ship-to for customer groups MD and
MF stopped with "Internal error: External no.assignment for reference
customer/customer". BAPI_CUSTOMER_CREATEFROMDATA needs internal customer
numbers; in S/4HANA the customer takes its business partner's number. The
address and sales area were then changed past the partner (ADDR_UPDATE,
CUSTOMER_UPDATE_SALES_AREA), and the e-mail was never read off the screen.
This audit keeps the fixes:

    python3 -I tools/cipla/audit_shp_to.py
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
RAW = open(os.path.join(ROOT, 'src/zsd_doc_shp_to_create.prog.abap'), encoding='utf-8').read()
SRC = '\n'.join(re.sub(r'(?<![`|\'])\s"\s.*$', '', l) for l in RAW.split('\n')
                if not l.lstrip().startswith(('*', '"')))
fail = []


def need(what, pat):
    if not re.search(pat, SRC, re.S):
        fail.append(what)


for fm, why in (('BAPI_CUSTOMER_CREATEFROMDATA', 'needs internal customer numbers - "External no.assignment for '
                                                  'reference customer/customer" in S/4HANA'),
                ('CUSTOMER_UPDATE_SALES_AREA', 'changes the sales area past the business partner'),
                ('ADDR_UPDATE', 'changes the address past the business partner'),
                ('ADDR_MEMORY_SAVE', 'saves an address past the business partner'),
                ('SD_CUSTOMER_MAINTAIN_ALL', 'maintains the customer past the business partner')):
    if re.search(rf"'{fm}'", SRC):
        fail.append(f'{fm} is called - it {why}')
if re.search(r'\b(UPDATE|MODIFY|INSERT)\s+(kna1|knb1|knvv|knvi|adrc|adr6|but000)\b', SRC, re.I):
    fail.append('a standard table is written directly')
if re.search(r'^\s*COMMIT WORK', SRC, re.M | re.I):
    fail.append('a bare COMMIT WORK - its outcome is not read')

need('the ship-to is not created through the business partner API', r'cl_md_bp_maintain=>maintain\(')
need('the customer is sent with a number - in S/4HANA it takes the business partner\'s',
     r"ls_data-customer-header-object_task = c_ins\.\s*\n")
if re.search(r'customer-header-object_instance-kunnr', SRC):
    fail.append('a customer number is sent - the account group\'s number range is external, the number comes from the BP')
need('the BP grouping is not taken from CVI for the account group (or its absence not reported)',
     r"SELECT SINGLE grouping FROM cvic_cust_to_bp1 WHERE account_group = @p_agrp INTO @lv_grp\..*?"
     r"IF lv_grp IS INITIAL\.\s*\n\s*ev_text = .*?bp_control-grouping = lv_grp\.")
need('the customer roles are not given', r"SELECT role FROM cvic_cust_to_bp2 WHERE account_group = @p_agrp.*?'FLCU01'")
need('the screen\'s address is not given to the business partner',
     r"APPEND ls_adr TO ls_data-partner-central_data-address-addresses\.")
for f in ('street', 'str_suppl1', 'str_suppl2', 'location', 'postl_cod1', 'city', 'country', 'region'):
    need(f'the address field {f} of the screen is not sent', rf"_bpa {f}\s+is_fld-")
need('the e-mail is not sent', r"ls_sm-contact-data-e_mail = is_fld-smtp_addr\.")
need('the telephone is not sent', r"ls_tel-contact-data-telephone = is_fld-tel_number\.")
need('the search term of the screen is not the partner\'s search term',
     r"bp_centraldata-searchterm1\s+= is_fld-sort1\.")
need('the e-mail is read off the screen as ADR6-SMTP_ADDR but looked for under another name',
     r"WHEN 'ADR6-SMTP_ADDR'\.\s*\n\s*gwa_field-smtp_addr = lwa_dynfld-fieldvalue\.")
need('the screen values of the previous SAVE stay in the work area', r"CLEAR gwa_field\.\s*\n\s*LOOP AT lta_dynfld")
need('the customer group of the screen does not reach the sales area',
     r"ls_sa-data-kdgrp\s+= is_fld-kdgrp\.\s*\n\s*ls_sa-datax-kdgrp = abap_true\.")
need('the plant of the screen does not become the delivering plant',
     r"ls_sa-data-vwerk\s+= is_fld-werks\.\s*\n\s*ls_sa-datax-vwerk = abap_true\.")
need('the reference sales area is not checked', r"FROM knvv\s*\n\s*WHERE kunnr = @p_rcust AND vkorg = @p_sorg.*?IF sy-subrc <> 0\.")
# what of the reference is the reference's own and must not be copied
for tab, f in (('KNA1', 'KUNNR'), ('KNA1', 'ADRNR'), ('KNA1', 'KTOKD'), ('KNA1', 'LOEVM'), ('KNA1', 'AUFSD'),
               ('KNA1', 'STCD3'), ('KNA1', 'J_1IPANNO'), ('KNA1', 'LIFNR'), ('KNA1', 'WERKS'), ('KNA1', 'STKZN'),
               ('KNB1', 'PERNR'), ('KNB1', 'SPERR'), ('KNVV', 'AUFSD'), ('KNVV', 'STATUS_OBJ_GUID')):
    var = {'KNA1': 'ls_kna1', 'KNB1': 'ls_knb1', 'KNVV': 'ls_knvv'}[tab]
    m = re.search(rf"copy\( EXPORTING is_from\s+= {var}\s*\n\s*it_skip\s+= VALUE #\((.*?)\)\s*\n\s*CHANGING", SRC, re.S)
    if not m or f'`{f}`' not in m.group(1):
        fail.append(f'{tab}-{f} of the reference customer is copied to the new ship-to')
if re.search(r'functions-functions', SRC):
    fail.append('partner functions are sent - with a new customer the API fails on them; SAP proposes them')
need('validation leftovers are not discarded before posting', r'validate_single\(.*?ENDTRY\.\s*\n\s*discard\( \)\.')
need('the commit\'s RETURN is not read',
     r"BAPI_TRANSACTION_COMMIT'\s*\n\s*EXPORTING wait\s+= abap_true\s*\n\s*IMPORTING return = ls_cret\.")
need('SAP\'s buffers are not emptied after a ship-to', r"CALL METHOD \('CMD_EI_API'\)=>\('INITIALIZE'\)\.")
need('a refused posting is not rolled back', r"METHOD discard\.\s*\n(?:\s*\".*\n)*\s*CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'\.")
need('the new customer is not read from the BP link (MDS_PPO2 can park the customer)',
     r"SELECT SINGLE customer FROM cvi_cust_link WHERE partner_guid = @lv_guid INTO @ev_kunnr\.")
need('a refusal is not shown with the screen kept', r"MESSAGE lv_msg TYPE lc_i DISPLAY LIKE lc_e\.\s*\n\s*CALL SCREEN 0110\.")

# ---- 06.12.2026, second check: grouping, ensure_create, refresh, double SAVE
need('the grouping is not checked against TBD001 - the account group of a customer created from a BP comes from there',
     r"SELECT bu_group FROM tbd001 WHERE ktokd = @p_agrp.*?IF lt_grp IS NOT INITIAL AND NOT line_exists\( lt_grp\[ bu_group = lv_grp \] \)\.")
need('the customer is not marked to be created with the partner', r"ls_data-ensure_create-create_customer = abap_true\.")
need('SAVE again on the unchanged screen creates a second, identical ship-to',
     r"IF gv_done IS NOT INITIAL AND gwa_field = gwa_done AND lv_key = gv_donekey\..*?RETURN\.\s*\n\s*ENDIF\.")
need('the ship-to just created is not remembered for the double-SAVE check',
     r"gwa_done\s+= gwa_field\.\s*\n\s*gv_done\s+= lv_customer\.\s*\n\s*gv_donekey = lv_key\.")
need('the tax classification of the line before goes into the next', r"LOOP AT lt_knvi INTO DATA\(ls_knvi\)\..*?CLEAR ls_ti\.")
need('the message of the line before is read into the next', r"DATA ls_r2 TYPE bapiret2\.\s*\n\s*CLEAR ls_r2\.")
need('the result of the previous SAVE is shown for this one', r"CLEAR : lv_msg,lv_customer\.\s*\n\s*lcl_shp_bp=>create\(")
need('a result of the previous ship-to is handed back', r"METHOD create\.\s*\n\s*CLEAR: ev_kunnr, ev_text\.")
need('a message of the previous ship-to is handed back', r"METHOD save\.\s*\n\s*rv = abap_false\.\s*\n\s*CLEAR ev_text\.")
cls = re.search(r"CLASS lcl_shp_bp DEFINITION.*?ENDCLASS\.\s*\n.*?CLASS lcl_shp_bp IMPLEMENTATION.*?ENDCLASS\.", SRC, re.S)
if not cls or re.search(r'\b(CLASS-DATA|STATICS)\b', cls.group(0)):
    fail.append('LCL_SHP_BP keeps data from one ship-to to the next (CLASS-DATA / STATICS)')

if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
print('clean - ZSD_DOC_SHP_TO_CREATE creates the ship-to with its business partner in one API call, '
      'copies the reference without what is the reference\'s own, and reads the new customer back')
