"""ZSD_MMS_RESIGNED_CUST_UPD blocks the customers of separated employees - and only those.

QA 03.12.2026: "it is not working" (file IPROMO_Terminated_employee_20261202).
The order block (KNA1-AUFSD 08) was set with SD_CUSTOMER_MAINTAIN_ALL, the
customer was looked for through the first address with the employee code as
search term, and the licence table was written from the table it was read
into. This audit keeps the fixes:

    python3 -I tools/cipla/audit_mms_resigned.py
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
RAW = open(os.path.join(ROOT, 'src/zsd_mms_resigned_cust_upd.prog.abap'), encoding='utf-8').read()
SRC = '\n'.join(re.sub(r'(?<![`|\'])\s"\s.*$', '', l) for l in RAW.split('\n')
                if not l.lstrip().startswith(('*', '"')))
fail = []


def need(what, pat):
    if not re.search(pat, SRC, re.S):
        fail.append(what)


if re.search(r'SD_CUSTOMER_MAINTAIN_ALL', SRC, re.I):
    fail.append('SD_CUSTOMER_MAINTAIN_ALL is called - in S/4HANA a customer is maintained through its business partner')
if re.search(r'\b(UPDATE|MODIFY|INSERT)\s+(kna1|knb1|knvv|but000)\b', SRC, re.I):
    fail.append('a standard table is written directly')
need('the order block is not set through the business partner API', r'cl_md_bp_maintain=>maintain\(')
need('more than the order block is sent - anything else sent could change',
     r"ls_data-customer-central_data-central-data-aufsd\s+= iv_aufsd\.\s*\n\s*"
     r"ls_data-customer-central_data-central-datax-aufsd\s+= abap_true\.\s*\n\s*\n\s*DATA lt_map")
need('validation leftovers are not discarded before posting', r'validate_single\(.*?ENDTRY\.\s*\n\s*discard\( \)\.')
need('the commit\'s RETURN is not read',
     r"BAPI_TRANSACTION_COMMIT'\s*\n\s*EXPORTING wait\s+= abap_true\s*\n\s*IMPORTING return = ls_cret\.")
need('SAP\'s customer buffer is not emptied after a customer', r"CALL METHOD \('CMD_EI_API'\)=>\('INITIALIZE'\)\.")
need('the block is reported as set without reading the customer again (MDS_PPO2 parks the error)',
     r"SELECT SINGLE aufsd FROM kna1 WHERE kunnr = @iv_kunnr INTO @lv_now\.\s*\n\s*IF lv_now <> iv_aufsd\.")
need('the customer is looked for through any address with the search term, not among the ZDOF customers',
     r"FROM kna1 AS k INNER JOIN adrc AS a ON a~addrnumber = k~adrnr\s*\n\s*FOR ALL ENTRIES IN @lta_emp\s*\n\s*"
     r"WHERE a~sort1 = @lta_emp-empcd\s*\n\s*AND k~ktokd = @co_ktokd")
# Every employee of the file is blocked, whatever the status column says (Cipla, 07.12.2026).
need('employees are left out by their status - Cipla wants every employee of the file blocked (07.12.2026)',
     r"DELETE lta_emp WHERE empcd IS INITIAL\.\s*\n")
if re.search(r'co_active|DELETE lta_emp WHERE[^.]*status|LOOP AT lta_emp[^.]*WHERE[^.]*status', SRC, re.I):
    fail.append('employees are filtered by their status - Cipla wants every employee of the file blocked (07.12.2026)')
need('the same employee is blocked twice in one run (two separations in the file)',
     r"SORT lta_emp BY empcd ASCENDING leav_dt DESCENDING\.\s*\n\s*DELETE ADJACENT DUPLICATES FROM lta_emp COMPARING empcd\.")
need('a row without a last working date keeps the date of the row before', r"FORM convert_al11_wa.*?CLEAR cwa_file\.")
need('the CR of a Windows line end stays in the line',
     r"REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf\(1\) IN lv_data WITH ``\.")
need('the licence rows are appended to the table they are looked up in - a row not found again blanks the '
     'other licence columns of the customer',
     r"READ TABLE lta_old INTO lwa_lic WITH KEY kunnr = wa_license_chk-kunnr\s*\n\s*BINARY SEARCH\..*?"
     r"APPEND lwa_lic TO lta_new\..*?MODIFY zsd_license_chk FROM TABLE lta_new\.")
if re.search(r'APPEND \w+ TO lta_old', SRC):
    fail.append('rows are appended to LTA_OLD, the table read by binary search')
if len(re.findall(r'MODIFY zsd_\w+ FROM TABLE \w+\.\s*\n(?:\s*\".*\n)*\s*COMMIT WORK\.', RAW)) < 3:
    fail.append('a Z table is not committed before the next file - a later rollback undoes it')
need('the file is deleted although it did not reach the archive',
     r"FORM archive_file.*?IF lv_step IS INITIAL\.\s*\n\s*DELETE DATASET u_file\.\s*\n\s*(?:ENDIF|ELSE)\.")
need('why SAP refused a block is not written to the log', r"CONCATENATE wa_msg-message '-' u_why INTO wa_msg-message")
# ---- QA 06.12.2026: "the program is not picking up the file from AL11"
if re.search(r"'EPS_GET_DIRECTORY_LISTING'", SRC):
    fail.append('the folder is listed with EPS_GET_DIRECTORY_LISTING - file names cut at 40 characters lose their .csv')
need('the folder is not listed with EPS2_GET_DIRECTORY_LISTING (names up to 200 characters)',
     r"CALL FUNCTION 'EPS2_GET_DIRECTORY_LISTING'\s*\n\s*EXPORTING\s*\n\s*iv_dir_name\s+= lv_dir")
need('a path without its closing separator puts the file name onto the folder name',
     r"IF lv_plen >= 0 AND lv_path\+lv_plen\(1\) <> '/' AND lv_path\+lv_plen\(1\) <> '\\'\.\s*\n\s*CONCATENATE lv_path '/' INTO lv_path\.")
need('the extension is taken after the first dot - a name with a dot in it is "no CSV"',
     r"substring_after\( val = lwa_files-name sub = '\.' occ = -1 \)")
for what, pat in (('a missing AL11 path', r"No AL11 path in ZPARAM_TABLE"),
                  ('an unreadable folder', r"could not be read \(EPS2_GET_DIRECTORY_LISTING"),
                  ('no matching file in the folder', r"No file named \{ co_file \} in"),
                  ('a file that cannot be opened', r"could not be opened: \{ lv_omsg \}")):
    need(f'{what} ends the job without a word in the job log', pat)

# ---- CRQ 07.12.2026: a file of Active employees only blocked nobody without a word; the archive failed
# unseen; an employee customer created in S/4HANA (code on BUT000 only) was never found
need('the employee customer is looked for on the address only - one created in S/4HANA carries the code on '
     'the business partner (BUT000-BU_SORT1) and is never blocked',
     r"FROM but000 AS b\s*\n\s*INNER JOIN cvi_cust_link AS l ON l~partner_guid = b~partner_guid\s*\n\s*"
     r"INNER JOIN kna1 AS k ON k~kunnr = l~customer\s*\n\s*FOR ALL ENTRIES IN @lta_emp\s*\n\s*"
     r"WHERE b~bu_sort1 = @lta_emp-empcd\s*\n\s*AND k~ktokd = @co_ktokd\s*\n\s*"
     r"APPENDING CORRESPONDING FIELDS OF TABLE @lta_cust\.\s*\n\s*SORT lta_cust BY sort1 kunnr\.")
need('the job log does not say how many rows were read and how many employees are to be blocked',
     r"MESSAGE \|\{ lv_rows \} employee row\(s\) read, \{ lv_nolwd \} without a last working date - not blocked, \| &&\s*\n\s*"
     r"\|\{ lines\( lta_emp \) \} employee\(s\) to block\| TYPE 'S'\.")
need('a file that could not be archived is not said in the job log',
     r"IF lv_step IS INITIAL\.\s*\n\s*DELETE DATASET u_file\.\s*\n\s*ELSE\..*?was processed but not archived to")

if re.search(r"'ARCHIVFILE_SERVER_TO_SERVER'", SRC):
    fail.append('the file is archived with ARCHIVFILE_SERVER_TO_SERVER - its paths are cut at 70 characters (SAPB-SAPPFAD): '
                'archived without its extension, or a longer name not at all (CRQ, 07.12.2026)')
need('the archive copy is not made with OPEN DATASET in binary mode on string paths',
     r"FORM archive_file\s+USING\s+u_file\s+TYPE string\s*\n\s*u_arcpath TYPE string\..*?"
     r"OPEN DATASET u_file FOR INPUT IN BINARY MODE MESSAGE lv_omsg\..*?OPEN DATASET u_arcpath FOR OUTPUT IN BINARY MODE MESSAGE lv_omsg\..*?"
     r"TRANSFER lv_data TO u_arcpath\.")
need('the file paths are fixed-length fields - a long path is cut',
     r"lv_file\s+TYPE string,\s*\n\s*lv_filename TYPE string,\s*\n\s*lv_arcpath\s+TYPE string[,.]")

if re.search(r"OPEN DATASET (?![^.]*\bMESSAGE\b)[^.]*\.", SRC):
    fail.append('an OPEN DATASET has no MESSAGE addition - a warning on activation, and the reason a file cannot '
                'be opened is lost')

# ---- CRQ 07.12.2026: "blocking is not happening" - and nothing in the log to see why
need('an employee without a customer of group ZDOF has no line in the log',
     r"IF lv_found = abap_false\.\s*\n\s*CLEAR wa_msg\..*?No customer of account group \{ co_ktokd \} has employee code")
need('a customer blocked already has no line in the log',
     r"IF lwa_cust-aufsd = co_aufsd\.\s*\n\s*CLEAR wa_msg\..*?is blocked already.*?CONTINUE\.")
need('LV_FOUND keeps the value of the employee before', r"LOOP AT lta_emp INTO wa_file\.\s*\n\s*DATA\(lv_found\) = abap_false\.")
need('the job log does not sum up what was blocked', r"customer\(s\) blocked, \{ lv_nold \} blocked already, \{ lv_nfail \} refused by SAP")

# ---- Cipla, mail "MMS employee code creation Stopped", 07.12.2026: points 3 and 4
need('an employee without a last working date is blocked - "should not be considered for block even if present in the file"',
     r"LOOP AT lta_emp INTO wa_file WHERE leav_dt IS INITIAL\..*?not blocked.*?ENDLOOP\.\s*\n\s*CLEAR wa_file\.\s*\n\s*"
     r"DELETE lta_emp WHERE leav_dt IS INITIAL\.")
need('an employee left out for his last working date has no line in the log',
     r"WHEN wa_file-lwd_txt IS INITIAL THEN `No last working date in the file - not blocked`")
need('the employee with the latest last working date is not the one kept (sorted after the undated rows went)',
     r"DELETE ADJACENT DUPLICATES FROM lta_emp COMPARING empcd\..*?DELETE lta_emp WHERE leav_dt IS INITIAL\.")
need('a last working date Excel wrote back (DD-MM-YYYY, DD.MM.YYYY) is not read - the employee is "without a date"',
     r"REPLACE ALL OCCURRENCES OF '-' IN lv_dtx WITH '/'\.\s*\n\s*REPLACE ALL OCCURRENCES OF '\.' IN lv_dtx WITH '/'\.")
need('a date the calendar does not have is taken (31/02)', r"CALL FUNCTION 'DATE_CHECK_PLAUSIBILITY'")
need('the day, month and year of the row before are used (not cleared)', r"CLEAR: lv_p1, lv_p2, lv_p3, lv_dd, lv_mm, lv_yy\.")

if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
print('clean - ZSD_MMS_RESIGNED_CUST_UPD sets the order block of the ZDOF customers of every employee in the file through the '
      'business partner API, reads it back, keeps the licence table\'s other columns and its own log')
