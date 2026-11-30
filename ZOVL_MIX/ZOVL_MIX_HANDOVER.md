# ZOVL_MIX – OVL ↔ M1xchange (TReDS) OData services for CPI

Code-based OData V2 services in SAP (OVL), called by SAP CPI. **No SEGW project is needed.**
Source spec: *M1xchange – ONGC VIDESH API Integration Documentation v1.0* (UAT).

| # | M1xchange API (PDF section) | SAP OData service | MPC / DPC classes |
|---|---|---|---|
| 1 | Vendor Details Pull `getVendorDetailsByPan` (3) | `ZOVL_MIX_VENDET_SRV` | `ZCL_OVL_MIX_VENDET_MPC` / `_DPC` |
| 2 | Vendor Onboarding / Bank Mapping `onboardVendor` (4) | `ZOVL_MIX_VENONB_SRV` | `ZCL_OVL_MIX_VENONB_MPC` / `_DPC` |
| 3 | Invoice Initiation `createAndAuthorizeFactor` (5) | `ZOVL_MIX_INVINI_SRV` | `ZCL_OVL_MIX_INVINI_MPC` / `_DPC` |
| 4 | Invoice Status `getTransactionDetails` (6) | `ZOVL_MIX_INVSTAT_SRV` | `ZCL_OVL_MIX_INVSTAT_MPC` / `_DPC` |

`ZCL_OVL_MIX_UTIL` is a helper class that all 4 services share.
Package: **ZOVL_MIX**.

## 1. Design

M1xchange hosts the REST APIs and OVL is the client, so CPI sits in between. Each SAP service has:

- a **read set** (CPI `GET`). It returns, from **standard** SAP data, what CPI must send to M1xchange.
- a **write-back set** (CPI `POST`, many records in one `$batch`). It stores M1xchange's response in **Z tables**.

Every write-back record is also inserted into **`ZOVL_MIX_LOG`**, so there is a full history with the raw record as JSON.

Property names are the JSON names from the PDF, so CPI mapping is 1:1. There are two kinds of exception:

- **SAP-only helper fields:** `Data_Check`, `FU_Group`, `Company_Code`, `Last_Status`, `Vendor_Id` in `InvStatusQuerySet`. CPI must **not** send these to M1xchange.
- **Names OData cannot use:** `PO/PI_Number`, `GRN/SRN_Number` and `GRN/SRN_Date` are exposed as `PO_PI_Number`, `GRN_SRN_Number` and `GRN_SRN_Date`. CPI renames them back in its mapping.

The same `$batch` fix as the exchange-rate service is already included in all 4 DPCs:
`CHANGESET_BEGIN` sets `cv_defer_mode = abap_false`, and `CHANGESET_END` does `COMMIT WORK`.

### Settings (only place to change) – `ZCL_OVL_MIX_UTIL`
| Constant | Value | Meaning |
|---|---|---|
| `GC_BUKRS` | `OVL` | Company code (vendors via LFB1, invoices via BSIK) |
| `GC_CURRENCY` | `INR` | Only INR invoices go to TReDS |
| `GC_PRODUCT_TYPE` | `Reverse Factoring` | PDF field `Product_Type` |
| `GC_PAYMENT_METHOD` | `Discounting` | PDF field `Payment_Method` ("Direct Payment" or "Discounting") – **confirm with OVL Finance** |
| `GC_BANK_COUNTRY` | `IN` | Preferred LFBK bank country |

## 2. Standard data used (source of the read sets)

| PDF field | SAP source |
|---|---|
| Vendor_Id | `LFA1-LIFNR` (sent without leading zeros) |
| Vendor_PAN / PAN_LIST | `LFA1-J_1IPANNO` |
| Vendor_GSTN | `LFA1-STCD3` |
| Vendor_Contact_Name | `KNVK-NAMEV`+`NAME1` (if no contact person: `LFA1-NAME1`) |
| Vendor_Contact_Designation | `TPFKT-VTEXT` of `KNVK-PAFKT` |
| Vendor_Contact_Email | `ADR6-SMTP_ADDR` (default address of `LFA1-ADRNR`) |
| Vendor_Contact_Phone | `ADR2-TEL_NUMBER` (default), else `LFA1-TELF1` |
| Vendor_Bank_Account_No | `LFBK-BANKN` + `LFBK-BKREF` (long Indian account numbers) |
| Vendor_IFSC | `LFBK-BANKL` (Indian bank key = IFSC) |
| Invoice_Number / Invoice_Date | `BSIK-XBLNR` / `BSIK-BLDAT` (DD-MM-YYYY) |
| Invoice_Amount / Approved_Amount | `BSIK-WRBTR` (sum per document; approved = full amount) |
| Due_Date | net due date from `ZFBDT` + `ZBD3T/ZBD2T/ZBD1T` |
| PO_PI_Number | `BSIK-EBELN` |
| GRN_SRN_Number / Date | latest `EKBE` GR / service entry (`VGABE` 1/9): `BELNR` / `BUDAT` |
| Commodity_Type / Commodity | PO item `EKPO-PSTYP` = 9 → Service, else Product / `EKPO-TXZ01`; without PO: Service |
| Internal_Reference_Number | `BELNR`(10) + `GJAHR`(4), e.g. `43001288702025` as in the PDF sample |
| Seller_Id | `ZOVL_MIX_SELLER` (filled by the Onboarding write-back) |

> Check in OVL: if IFSC is stored in `BNKA-SWIFT` and not in the bank key, change one line in
> `ZCL_OVL_MIX_UTIL=>GET_VENDORS` (`ls_v-ifsc = ls_lfbk-bankl`).

## 3. Z tables (SE11, package ZOVL_MIX)

Create every table as a transparent table with delivery class **A** and Data Browser/Table View Maint. set to **Display/Maintenance Allowed**.
Technical settings: data class **APPL1**, size category **0**.
Enter each field with **Predefined Type** (the button in SE11 Fields tab) unless a data element is given.

### ZOVL_MIX_LOG – every record received from CPI
| Field | Key | Type | Len |
|---|---|---|---|
| MANDT | ✔ | MANDT (data element) | |
| LOG_ID | ✔ | CHAR | 32 |
| INTERFACE | | CHAR | 10 |
| ENTITY_SET | | CHAR | 40 |
| OBJ_KEY | | CHAR | 70 |
| STATUS | | CHAR | 40 |
| ERR_CODE | | CHAR | 20 |
| MESSAGE | | CHAR | 255 |
| PAYLOAD | | STRING | 0 |
| ERNAM | | ERNAM (data element) | |
| ERDAT | | ERDAT (data element) | |
| ERZET | | ERZET (data element) | |

### ZOVL_MIX_VDET – Vendor Details (latest per PAN)
| Field | Key | Type | Len |
|---|---|---|---|
| MANDT | ✔ | MANDT | |
| PAN | ✔ | CHAR | 10 |
| LIFNR | | LIFNR | |
| SELLER_NAME | | CHAR | 132 |
| IS_LINKED | | CHAR | 5 |
| SELLER_ID | | CHAR | 20 |
| UDHYAM_REG_NO | | CHAR | 30 |
| UDHYAM_REG_DATE | | CHAR | 25 |
| ORG_TYPE | | CHAR | 60 |
| TYPE_OF_DATA | | CHAR | 10 |
| INCORPORATION_DATE | | CHAR | 25 |
| DATE_OF_COMMENCEMENT | | CHAR | 25 |
| DT_CHG_ENTERPRISE_TYPE | | CHAR | 25 |
| NIC_2_DIGIT | | CHAR | 2 |
| NIC_4_DIGIT | | CHAR | 4 |
| NIC_5_DIGIT | | CHAR | 5 |
| NIC_DESCRIPTION | | CHAR | 255 |
| MAJOR_ACTIVITY | | CHAR | 40 |
| DIC | | CHAR | 60 |
| MSME_DFO | | CHAR | 60 |
| OFFICIAL_ADDRESS | | CHAR | 255 |
| UNIT_PLANT_ADDRESS | | CHAR | 255 |
| SOCIAL_CATEGORY | | CHAR | 30 |
| GENDER | | CHAR | 20 |
| CONTACT_NUMBER | | CHAR | 30 |
| EMAIL_ID | | CHAR | 241 |
| GST_REGISTRATION_NUMBER | | CHAR | 15 |
| REG_AGENCY | | CHAR | 20 |
| DEREG_DATE | | CHAR | 25 |
| ERROR_CODE | | CHAR | 20 |
| ERROR_DESCRIPTION | | CHAR | 255 |
| ERNAM / ERDAT / ERZET | | data elements | |

### ZOVL_MIX_VCLS – MSME classification per year
| Field | Key | Type | Len |
|---|---|---|---|
| MANDT | ✔ | MANDT | |
| PAN | ✔ | CHAR | 10 |
| CLASS_YEAR | ✔ | CHAR | 7 |
| ENTERPRISE_TYPE | | CHAR | 30 |
| CLASSIFICATION_DATE | | CHAR | 25 |
| ERDAT / ERZET | | data elements | |

### ZOVL_MIX_VBNK – bank details on record at M1xchange
| Field | Key | Type | Len |
|---|---|---|---|
| MANDT | ✔ | MANDT | |
| PAN | ✔ | CHAR | 10 |
| IFSC_CODE | ✔ | CHAR | 11 |
| ACCOUNT_NUMBER | ✔ | CHAR | 35 |
| ERDAT / ERZET | | data elements | |

### ZOVL_MIX_SELLER – vendor ↔ M1xchange Seller_Id (onboarding result)
| Field | Key | Type | Len |
|---|---|---|---|
| MANDT | ✔ | MANDT | |
| LIFNR | ✔ | LIFNR | |
| SELLER_ID | | CHAR | 20 |
| VENDOR_PAN | | CHAR | 10 |
| VENDOR_GSTN | | CHAR | 18 |
| VENDOR_CONTACT_NAME | | CHAR | 80 |
| VENDOR_BANK_ACCOUNT_NO | | CHAR | 40 |
| VENDOR_IFSC | | CHAR | 15 |
| STATUS | | CHAR | 10 |
| MESSAGE | | CHAR | 255 |
| ERROR_CODE | | CHAR | 20 |
| ERNAM / ERDAT / ERZET | | data elements | |

### ZOVL_MIX_FU – Factoring Unit result per FI document
| Field | Key | Type | Len |
|---|---|---|---|
| MANDT | ✔ | MANDT | |
| BUKRS | ✔ | BUKRS | |
| BELNR | ✔ | BELNR_D | |
| GJAHR | ✔ | GJAHR | |
| LIFNR | | LIFNR | |
| INVOICE_NUMBER | | CHAR | 30 |
| FACTOR_NAME | | CHAR | 30 |
| UNIQUE_REFERENCE_ID | | CHAR | 30 |
| FACTOR_ID | | CHAR | 30 |
| SUCCESS | | CHAR | 5 |
| ERROR_CODE | | CHAR | 20 |
| ERROR_DESCRIPTION | | CHAR | 255 |
| LAST_STATUS | | CHAR | 60 |
| LAST_STATUS_CODE | | CHAR | 40 |
| ERNAM / ERDAT / ERZET | | data elements | |

Add a secondary index on `FACTOR_NAME`; the Invoice Status service uses it for update and select.

### ZOVL_MIX_FUST – latest status per FU + invoice
| Field | Key | Type | Len |
|---|---|---|---|
| MANDT | ✔ | MANDT | |
| FACTOR_NAME | ✔ | CHAR | 30 |
| INVOICE_NUMBER | ✔ | CHAR | 30 |
| VENDOR_ID | | CHAR | 20 |
| STATUS | | CHAR | 60 |
| STATUSCODE | | CHAR | 40 |
| DUE_DATE | | CHAR | 10 |
| APPROVEDAMT | | CHAR | 20 |
| INVOICE_AMOUNT | | CHAR | 20 |
| INVOICE_DATE | | CHAR | 10 |
| APPROVED_AMOUNT | | CHAR | 20 |
| GRN_DATE | | CHAR | 10 |
| M1X_TIMESTAMP | | CHAR | 30 |
| ERROR_CODE | | CHAR | 20 |
| ERROR_DESCRIPTION | | CHAR | 255 |
| ERNAM / ERDAT / ERZET | | data elements | |

## 4a. Fast path – import with abapGit standalone (`ZABAPGIT_STANDALONE`)

`ZOVL_MIX_abapgit.zip` contains the 9 classes and the 7 tables, so you can skip steps 1–2 below.

1. Create package `ZOVL_MIX` in SE21/SE80 (local or transportable).
2. Run `ZABAPGIT_STANDALONE` and choose **New Offline** (repository name `ZOVL_MIX`, package `ZOVL_MIX`, folder logic **Prefix**).
3. In the repository, choose **Import zip** and select `ZOVL_MIX_abapgit.zip` → **Pull**. Activate any objects that are still inactive.
4. Continue with **step 3 below** (`/IWBEP/REG_MODEL`). Service registration is not part of the zip.

Optional: create a secondary index on `ZOVL_MIX_FU-FACTOR_NAME` in SE11.

## 4. Build steps (no SEGW)

Build in this order, because each step depends on the one before.

1. **SE11** – create and activate the 7 tables above.
2. **SE24** – create the classes in this order. Use the source-code based editor (*Utilities → Settings → Class Builder → Source code-based*), paste the full file, then activate.
   1. `ZCL_OVL_MIX_UTIL`
   2. the 4 MPC classes: `ZCL_OVL_MIX_VENDET_MPC`, `_VENONB_MPC`, `_INVINI_MPC`, `_INVSTAT_MPC`
   3. the 4 DPC classes: `ZCL_OVL_MIX_VENDET_DPC`, `_VENONB_DPC`, `_INVINI_DPC`, `_INVSTAT_DPC`
3. **/IWBEP/REG_MODEL** – do this once per service:
   - Technical Model Name `ZOVL_MIX_VENDET_MDL`, Version `1` → Create
   - Model Provider Class `ZCL_OVL_MIX_VENDET_MPC` → Save in package `ZOVL_MIX`

   Repeat with `ZOVL_MIX_VENONB_MDL`, `ZOVL_MIX_INVINI_MDL` and `ZOVL_MIX_INVSTAT_MDL`.
4. **/IWBEP/REG_SERVICE** – do this once per service:
   - Technical Service Name `ZOVL_MIX_VENDET_SRV`, Version `1` → Create
   - Data Provider Class `ZCL_OVL_MIX_VENDET_DPC` → Save
   - Press **Assign Model** and choose `ZOVL_MIX_VENDET_MDL`, version 1

   Repeat for `ZOVL_MIX_VENONB_SRV`, `ZOVL_MIX_INVINI_SRV` and `ZOVL_MIX_INVSTAT_SRV`.
5. **/IWFND/MAINT_SERVICE** → Add Service:
   - System Alias `LOCAL`
   - Technical Service Name `ZOVL_MIX*` → Get Services
   - Select all 4 → Add Selected Services (package `ZOVL_MIX`)
6. Run **/IWBEP/CACHE_CLEANUP** and **/IWFND/CACHE_CLEANUP**.
7. Check `$metadata` for each service, e.g. `/sap/opu/odata/sap/ZOVL_MIX_VENDET_SRV/$metadata`.

**After any change to an MPC:** raise the `lc_changed` timestamp in its `GET_LAST_MODIFIED` method, then run both cache cleanups again.

## 5. Gateway Client tests (/IWFND/GW_CLIENT)

**Read sets:**

```
GET /sap/opu/odata/sap/ZOVL_MIX_VENDET_SRV/VendorPanSet?$format=json&$top=10
GET /sap/opu/odata/sap/ZOVL_MIX_VENONB_SRV/VendorOnboardSet?$filter=Data_Check eq 'OK'&$format=json
GET /sap/opu/odata/sap/ZOVL_MIX_VENONB_SRV/VendorOnboardSet?$filter=Vendor_Id eq '100001'&$format=json
GET /sap/opu/odata/sap/ZOVL_MIX_INVINI_SRV/InvoiceInitSet?$format=json
GET /sap/opu/odata/sap/ZOVL_MIX_INVSTAT_SRV/InvStatusQuerySet?$format=json
```

**Write-backs.** The request body is JSON only; do not paste headers into the body.

```
POST /sap/opu/odata/sap/ZOVL_MIX_VENONB_SRV/VendorOnboardStatSet
{ "Vendor_Id":"100001","Seller_Id":"SELLER00001","Vendor_PAN":"AAACC2498P",
  "Vendor_GSTN":"16CJJPP0638R1ZI","Vendor_Contact_Name":"Ramesh Kumar",
  "Vendor_Bank_Account_No":"341901500","Vendor_IFSC":"ICIC0000713",
  "Status":"Success","Message":"Successfully Processed","Error_Code":"" }

POST /sap/opu/odata/sap/ZOVL_MIX_VENDET_SRV/VendorDetailSet
{ "PAN":"AAGCA2119R","SELLER_NAME":"M/S AAKASH EXPLORATION SERVICES LIMITED",
  "IS_LINKED":"true","SELLER_ID":"SELLER00002575","UDHYAM_REG_NO":"UDYAM-GJ-01-0006970",
  "NIC_2_DIGIT":"09","NIC_4_DIGIT":"0910","NIC_5_DIGIT":"09104",
  "GST_REGISTRATION_NUMBER":"07AAGCA2119R6Z9","REG_AGENCY":"M1EX" }

POST /sap/opu/odata/sap/ZOVL_MIX_INVINI_SRV/FactoringUnitStatSet
{ "Company_Code":"OVL","Internal_Reference_Number":"43001288702025",
  "Invoice_Number":"BPS/BLR/9/25-26","Vendor_Id":"100001",
  "Factor_Name":"RF-030722-000001","Unique_Reference_Id":"RF-030722-000001",
  "success":"true","Error_Code":"","Error_Description":"","FactorId":"" }

POST /sap/opu/odata/sap/ZOVL_MIX_INVSTAT_SRV/InvStatusResultSet
{ "Factor_Name":"RF-040322-000011","Invoice_Number":"INV1","Vendor_ID":"",
  "Status":"Action Pending on Buyer Authorizer","StatusCode":"Buyer_Auth",
  "Due_Date":"30/04/2022","ApprovedAmt":"3000.46","Invoice_Amount":"1000.23",
  "Invoice_Date":"18/09/2017","Approved_Amount":"1000.23","GRN_Date":"20/09/2017",
  "Timestamp":"2022-03-04 19:12:19.232","Error_Code":"","Error_Description":"" }
```

Afterwards, check the Z tables and `ZOVL_MIX_LOG` in SE16N.

## 6. CPI iFlows (one per interface)

All 4 iFlows follow the same pattern:

- **SAP leg:** OData V2 receiver, with CSRF enabled.
  - Read set: operation **Query (GET)**.
  - Write-back: operation **Create (POST)** with **Batch Processing ON**.
- **M1xchange leg:** HTTP receiver.
  - `POST https://uat.m1xchange.com:8473/IntegrationService/integration/...`
  - Header `Authorization: <API key>`. M1xchange gives OVL its own key at UAT.
  - `Content-Type: application/json`
  - **Firewall:** 103.25.172.132:8473 must be open in both directions (PDF section 9).
- **Timeout:** set the OData receiver timeout to 300000 ms. For large volumes, use `$top`/`$skip` or a splitter with about 50 records per write-back batch. This is the same fix as for the exchange-rate timeout.

| iFlow | Read (GET) | Build M1x request | M1x endpoint | Write back (POST $batch) |
|---|---|---|---|---|
| Vendor Details | `VendorPanSet` | `{"PAN_LIST":[PAN,...]}` | `/api/getVendorDetailsByPan` | `VendorDetailSet` per `PAN_DATA_LIST[]` with `NIC_DETAILS.*` flattened; `VendorClassSet` per `CLASSIFICATION_DETAILS[]` + parent `PAN`; `VendorBankSet` per `BANK_DETAILS[]` + parent `PAN` |
| Vendor Onboarding | `VendorOnboardSet?$filter=Data_Check eq 'OK'` | JSON array of the 13 fields (drop `Data_Check`) | `/api/onboardVendor` | `VendorOnboardStatSet` per response array entry |
| Invoice Initiation | `InvoiceInitSet` | group rows by `FU_Group`; one JSON per FU: header fields once + `"Invoices":[{Invoice_Number, Invoice_Amount, Approved_Amount, Invoice_Date, "PO/PI_Number", "GRN/SRN_Number", "GRN/SRN_Date", Internal_Reference_Number}]` (drop `FU_Group`, `Company_Code`) | `/hpcl/createAndAuthorizeFactor` *(path exactly as in the PDF)* | `FactoringUnitStatSet` **once per invoice** of that FU: `Factoring_Units[0].Status.*`, `Factor_Name`, `FactorId` + `Company_Code`, `Internal_Reference_Number`, `Invoice_Number`, `Vendor_Id` taken from the request |
| Invoice Status | `InvStatusQuerySet` | `{"Flag_Search":"FU","Factoring_Units":[Factor_Name,...],"Invoice_Numbers":[],"Internal_Reference_Numbers":[]}` | `/transaction/getTransactionDetails` | `InvStatusResultSet` per `Factoring_Units[].Invoices[]` (FU fields repeated). For "No Records Found", send 1 row with `Factor_Name` + `Error_Code`/`Error_Description` |

Run order and dependencies:

1. **Onboarding must run before Invoice Initiation.** Only vendors with a `Seller_Id` in `ZOVL_MIX_SELLER` get invoices.
2. **Invoice Initiation must run before Invoice Status.** Only FUs with `success = true` in `ZOVL_MIX_FU` are queried.
3. **Vendor Details is independent** and can run any time.

**Re-send rules:**

- **Invoice Initiation:** a document is not returned again once `ZOVL_MIX_FU-SUCCESS = true` or it failed with `M1_0003` (duplicate). Other failures are picked up again on the next run.
- **Invoice Status:** FUs with a final status (Settled, Funded, Expired, Discard, …, see PDF section 8) are not polled again.
- **Explicit `$filter`:** with `$filter` on `Vendor_Id` or `Factor_Name`, the record is returned regardless of these rules.

## 7. Open points to confirm with OVL

1. `GC_PAYMENT_METHOD`: should it be `Discounting` or `Direct Payment`?
2. `Approved_Amount`: is it the full invoice amount (current logic), or net of TDS/retention?
3. IFSC: is it stored in `LFBK-BANKL` (current logic) or in `BNKA-SWIFT`?
4. Does company code `OVL` match the OVL system? If not, change `GC_BUKRS`.
5. M1xchange UAT API key, and the firewall opening for 103.25.172.132:8473 (Basis/Network).
