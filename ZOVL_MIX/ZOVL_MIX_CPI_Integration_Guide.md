# OVL – M1xchange (TReDS) Integration: SAP OData Services for CPI

**Audience:** SAP CPI integration team
**From:** OVL SAP ABAP / Gateway team
**SAP package:** ZOVL_MIX
**Reference:** *M1xchange – ONGC VIDESH API Integration Documentation v1.0 (UAT)*

## 1. Purpose

OVL must exchange data with the M1xchange TReDS platform through 4 REST/JSON APIs that M1xchange hosts.
CPI is the middleware. For each API, SAP provides one OData V2 service:

- **Read set (GET):** CPI reads from SAP what has to be sent to M1xchange.
- **Write-back set (POST, `$batch`):** CPI posts M1xchange's response back into SAP.

| # | Interface | M1xchange API (PDF section) | SAP OData service |
|---|---|---|---|
| 1 | Vendor Details Pull | `getVendorDetailsByPan` (3) | `ZOVL_MIX_VENDET_SRV` |
| 2 | Vendor Onboarding / Bank Mapping | `onboardVendor` (4) | `ZOVL_MIX_VENONB_SRV` |
| 3 | Invoice Initiation (Factoring Unit) | `createAndAuthorizeFactor` (5) | `ZOVL_MIX_INVINI_SRV` |
| 4 | Invoice Status Query | `getTransactionDetails` (6) | `ZOVL_MIX_INVSTAT_SRV` |

Every iFlow has the same 4 steps:

```
 [Timer] -> (1) GET SAP read set -> (2) map to M1x JSON -> (3) POST M1xchange
         -> (4) map M1x JSON response -> POST $batch SAP write-back set
```

## 2. Connection details – SAP side

| Item | Value |
|---|---|
| Protocol | OData V2 over HTTPS |
| Base URL | `https://<sap-host>:<port>/sap/opu/odata/sap/<SERVICE>/` *(OVL Basis to provide)* |
| Client | `?sap-client=<client>` *(OVL Basis to provide)* |
| Authentication | Basic, with the technical user `<user>` *(OVL Basis to provide; role covers the 4 services)* |
| CSRF | **Required** for POST/`$batch`. Enable *CSRF Protected* in the adapter. |
| Metadata | `<Base URL>$metadata` |
| Formats | Both XML (Atom) and JSON are supported; the CPI adapter uses XML. |

Field rules:

- **Property names are case-sensitive.** They are the JSON names from the M1xchange PDF, e.g. `Vendor_Id`, `PAN`, `Factor_Name`.
- **All properties are `Edm.String`.** Send dates and amounts exactly as M1xchange returns them.

### 2.1 CPI adapter settings (OData V2 receiver)

| Setting | Read (GET) | Write-back (POST) |
|---|---|---|
| Operation | Query (GET) | Create (POST) |
| Resource path | read entity set (see section 3) | write-back entity set |
| Query options | as per section 3 (e.g. `$filter=Data_Check eq 'OK'`) | – |
| Batch processing | – | **ON** |
| CSRF Protected | ON | ON |
| Timeout | 300000 ms | 300000 ms |
| Records per `$batch` | – | up to 50 (split larger volumes) |

**Generating the XSD:** use *Model Operation* on the `$metadata` to generate the XSD for each entity set. The batch node names are always:

```
batchParts / batchChangeSet / batchChangeSetPart / method + <EntitySet>/<EntityType>
```

### 2.2 Connection details – M1xchange side (from the PDF)

| Item | Value |
|---|---|
| UAT base | `https://uat.m1xchange.com:8473/IntegrationService/integration` |
| Method | POST, `Content-Type: application/json` |
| Auth header | `Authorization: <API key>`. The OVL-specific UAT key is issued by M1xchange. |
| Firewall | 103.25.172.132 : 8473, open in both directions (PDF section 9) |
| Production | Host and port are shared by M1xchange after UAT sign-off. |

## 3. Interface details

### 3.1 Vendor Details Pull – `ZOVL_MIX_VENDET_SRV`

**Step 1 – Read from SAP:** `GET VendorPanSet`

| Property | Len | Use |
|---|---|---|
| `PAN` (key) | 10 | One item of `PAN_LIST[]` |
| `VENDOR_ID` | 10 | SAP vendor code, for information only – **do not send** |

Optional query options:
- `$filter=PAN eq 'AAGCA2119R'`
- `$filter=VENDOR_ID eq '100001'`
- `$top=n` / `$skip=n`

**Step 2 – Build the M1xchange request:**
```json
{ "PAN_LIST": [ "AAGCA2119R", "AAIPQ6704D" ] }
```
Send at most 50 PANs per call.

**Step 3 – Call M1xchange:** `POST .../api/getVendorDetailsByPan`

**Step 4 – Write the response back to SAP.** There are 3 write-back entity sets. Use 3 Request-Reply calls, each in its own `$batch`.

| SAP entity set | One record per | Mapping |
|---|---|---|
| `VendorDetailSet` | `PAN_DATA_LIST[]` | All scalar fields with the same names. `NIC_DETAILS.NIC_2_DIGIT/NIC_4_DIGIT/NIC_5_DIGIT/NIC_DESCRIPTION` go to the properties of the same name (flattened). |
| `VendorClassSet` | `PAN_DATA_LIST[].CLASSIFICATION_DETAILS[]` | `PAN` = parent `PAN_DATA_LIST[].PAN`; `CLASSIFICATION_YEAR`, `ENTERPRISE_TYPE`, `CLASSIFICATION_DATE` |
| `VendorBankSet` | `PAN_DATA_LIST[].BANK_DETAILS[]` | `PAN` = parent PAN; `IFSC_CODE`, `ACCOUNT_NUMBER`. Entries where both are empty can be skipped. |

`VendorDetailSet` properties: `PAN` (key, mandatory), `SELLER_NAME`, `IS_LINKED`, `SELLER_ID`, `UDHYAM_REG_NO`, `UDHYAM_REG_DATE`, `ORG_TYPE`, `TYPE_OF_DATA`, `INCORPORATION_DATE`, `DATE_OF_COMMENCEMENT`, `DATE_OF_CHANGE_OF_ENTERPRISE_TYPE`, `NIC_2_DIGIT`, `NIC_4_DIGIT`, `NIC_5_DIGIT`, `NIC_DESCRIPTION`, `MAJOR_ACTIVITY`, `DIC`, `MSME_DFO`, `OFFICIAL_ADDRESS`, `UNIT_PLANT_ADDRESS`, `SOCIAL_CATEGORY`, `GENDER`, `CONTACT_NUMBER`, `EMAIL_ID`, `GST_REGISTRATION_NUMBER`, `REG_AGENCY`, `DEREG_DATE`, `ERROR_CODE`, `ERROR_DESCRIPTION`.

Samples: `VENDET_VendorDetailSet_batch.xml`, `VENDET_VendorClassSet_batch.xml`, `VENDET_VendorBankSet_batch.xml`.

### 3.2 Vendor Onboarding / Bank Mapping – `ZOVL_MIX_VENONB_SRV`

**Step 1 – Read from SAP:** `GET VendorOnboardSet?$filter=Data_Check eq 'OK'`

What SAP returns:
- **By default:** OVL vendors with a PAN that are **not yet onboarded**, i.e. no Seller_Id stored in SAP.
- **Re-onboarding one vendor** (e.g. after a bank change): add `$filter=Vendor_Id eq '100001'`.

| Property | Len | M1x mandatory | Note |
|---|---|---|---|
| `Vendor_Id` (key) | 10 | Yes | |
| `Vendor_PAN` | 10 | Yes | |
| `Vendor_GSTN` | 18 | Yes | |
| `Vendor_Contact_Name` | 80 | Yes | |
| `Vendor_Contact_Email` | 241 | Yes | |
| `Vendor_Contact_Phone` | 30 | Yes | |
| `Vendor_Contact_Designation` | 40 | No | |
| `Vendor_Bank_Account_No` | 40 | Yes | |
| `Vendor_IFSC` | 15 | Yes | |
| `Data_Mismatch_Consent` | 10 | No | sent empty |
| `Buyer_PAN` | 10 | No | sent empty |
| `Buyer_GSTN` | 18 | No | sent empty |
| `Payment_Method` | 30 | No | sent empty |
| `Data_Check` | 255 | – | **SAP only – do not send.** `OK`, or e.g. `Missing: GSTN,Email` |

**Step 2 – Build the M1xchange request:** a JSON **array** with one object per vendor, containing the 13 fields above and without `Data_Check`. For an example, see PDF section 4.2.

**Step 3 – Call M1xchange:** `POST .../api/onboardVendor`

**Step 4 – Write back to SAP:** `VendorOnboardStatSet`, one record per response array entry. All names are 1:1.

| Property | Note |
|---|---|
| `Vendor_Id` (key) | Mandatory |
| `Seller_Id` | Stored as the vendor's M1xchange Seller ID. This is a prerequisite for Invoice Initiation. |
| `Vendor_PAN`, `Vendor_GSTN`, `Vendor_Contact_Name`, `Vendor_Bank_Account_No`, `Vendor_IFSC` | echoed |
| `Status`, `Message`, `Error_Code` | `Success` / `Failed` |

Sample: `VENONB_VendorOnboardStatSet_batch.xml`.

### 3.3 Invoice Initiation – `ZOVL_MIX_INVINI_SRV`

**Step 1 – Read from SAP:** `GET InvoiceInitSet` returns **one row per invoice**.

SAP returns open OVL vendor invoices that meet all of these:
- currency INR;
- due date in the future;
- vendor already has a Seller_Id;
- not already accepted by M1xchange (and not rejected as a duplicate).

Optional filters: `Vendor_Id`, `Company_Code`, `Invoice_Number`.

| Property | Level | Note |
|---|---|---|
| `Company_Code` (key) | SAP | **Do not send.** Keep it for write-back. |
| `Internal_Reference_Number` (key) | Invoice | `BELNR`+`GJAHR`, e.g. `43001288702025`. Send it, and keep it for write-back. |
| `FU_Group` | SAP | **Do not send.** Group rows by this value: 1 group = 1 Factoring Unit. |
| `Vendor_Id`, `Seller_Id`, `Product_Type`, `Due_Date`, `Commodity_Type`, `Commodity`, `Delivery_Unit`, `Vendor_PAN`, `Vendor_GSTN`, `Vendor_Contact_Name`, `Vendor_Contact_Email`, `Vendor_Contact_Phone`, `Vendor_Contact_Designation`, `Vendor_Bank_Account_No`, `Vendor_IFSC`, `Data_Mismatch_Consent`, `Buyer_PAN`, `Buyer_GSTN`, `Payment_Method` | FU header | Identical on every row of a group. Take them from the first row. |
| `Invoice_Number`, `Invoice_Amount`, `Invoice_Date`, `Approved_Amount` | Invoice | → `Invoices[]` |
| `PO_PI_Number`, `GRN_SRN_Number`, `GRN_SRN_Date` | Invoice | → `Invoices[]` as **`PO/PI_Number`, `GRN/SRN_Number`, `GRN/SRN_Date`** (OData doesn't allow `/`) |

**Step 2 – Build the M1xchange request:** one JSON per `FU_Group`, in the format of PDF section 5.2. Use a General Splitter or a Groovy script, then loop over the groups.
```json
{ "Vendor_Id":"100001", "Seller_Id":"SELLER00085895", "Product_Type":"Reverse Factoring",
  "Due_Date":"21-03-2026", "Commodity_Type":"Service", "Commodity":"Service", "Delivery_Unit":"",
  "Vendor_PAN":"AAACC2498P", "Vendor_GSTN":"16CJJPP0638R1ZI", "Vendor_Contact_Name":"Ramesh Kumar",
  "Vendor_Contact_Email":"ramesh@example.com", "Vendor_Contact_Phone":"9876543210",
  "Vendor_Contact_Designation":"", "Vendor_Bank_Account_No":"341901500", "Vendor_IFSC":"ICIC0000713",
  "Data_Mismatch_Consent":"", "Buyer_PAN":"", "Buyer_GSTN":"", "Payment_Method":"Discounting",
  "Invoices":[ { "Invoice_Number":"BPS/BLR/9/25-26", "Invoice_Amount":"1746987.36",
                 "Approved_Amount":"1746987.36", "Invoice_Date":"13-03-2026",
                 "PO/PI_Number":"0071973039", "GRN/SRN_Number":"", "GRN/SRN_Date":"13-03-2026",
                 "Internal_Reference_Number":"43001288702025" } ] }
```

**Step 3 – Call M1xchange:** `POST .../hpcl/createAndAuthorizeFactor` (the path exactly as in the PDF; M1xchange to confirm the path for OVL).

**Step 4 – Write back to SAP:** `FactoringUnitStatSet`. Post **one record per invoice** of the Factoring Unit; the FU result is repeated on each.

| Property | Source |
|---|---|
| `Company_Code` (key) | read row (step 1) |
| `Internal_Reference_Number` (key) | read row (step 1). **Mandatory, 14 digits.** |
| `Invoice_Number`, `Vendor_Id` | read row (step 1) |
| `Factor_Name` | `Factoring_Units[0].Factor_Name` |
| `Unique_Reference_Id` | `Factoring_Units[0].Status.Unique_Reference_Id` |
| `success` | `Factoring_Units[0].Status.success` (`true` / `false`) |
| `Error_Code`, `Error_Description` | `Factoring_Units[0].Status.Error_Code / Error_Description` |
| `FactorId` | `Factoring_Units[0].FactorId` |

What happens next time:
- `success = true`, or error **M1_0003** (duplicate): the invoice is not offered again.
- Any other error: the invoice comes back in the next read, after it has been corrected in SAP.

Sample: `INVINI_FactoringUnitStatSet_batch.xml`.

### 3.4 Invoice Status Query – `ZOVL_MIX_INVSTAT_SRV`

**Step 1 – Read from SAP:** `GET InvStatusQuerySet` returns Factoring Units that were created successfully and are not yet in a final status (Settled, Funded, Expired, Discard, … – see PDF section 8). To query any single FU: `$filter=Factor_Name eq 'RF-030722-000001'`.

| Property | Use |
|---|---|
| `Factor_Name` (key) | → `Factoring_Units[]` |
| `Flag_Search` | always `FU` |
| `Vendor_Id`, `Last_Status` | SAP info – **do not send** |

**Step 2 – Build the M1xchange request:**
```json
{ "Flag_Search":"FU", "Factoring_Units":["RF-030722-000001","RF-040322-000011"],
  "Invoice_Numbers":[], "Internal_Reference_Numbers":[] }
```

**Step 3 – Call M1xchange:** `POST .../transaction/getTransactionDetails`

**Step 4 – Write back to SAP:** `InvStatusResultSet`, one record per `Factoring_Units[].Invoices[]`. The FU-level fields are repeated on every record.

| Property | Source |
|---|---|
| `Factor_Name` (key) | `Factoring_Units[].Factor_Name`. **Mandatory.** |
| `Invoice_Number` (key) | `Invoices[].Invoice_Number`. Blank if the FU has no invoices. |
| `Vendor_ID`, `Status`, `StatusCode`, `Due_Date`, `ApprovedAmt` | `Factoring_Units[].*` |
| `Invoice_Amount`, `Invoice_Date`, `Approved_Amount`, `GRN_Date` | `Invoices[].*` |
| `Timestamp` | root `Timestamp` |
| `Error_Code`, `Error_Description` | root. For *No Records Found* (`M1_0019`), post one record per queried `Factor_Name` with a blank `Invoice_Number` and the error. |

Sample: `INVSTAT_InvStatusResultSet_batch.xml`.

## 4. Run order and schedule (proposal)

| Order | iFlow | Suggested schedule | Depends on |
|---|---|---|---|
| 1 | Vendor Details Pull | daily | – |
| 2 | Vendor Onboarding | daily | – |
| 3 | Invoice Initiation | daily, after Onboarding | Seller_Id from interface 2 |
| 4 | Invoice Status | every 4 hours | Factor_Name from interface 3 |

## 5. Responses and error handling

| Call | Success | Failure |
|---|---|---|
| `GET` read set | HTTP 200. An empty list is valid (nothing to send) and ends the run. | 4xx/5xx. Retry; see SAP `/IWFND/ERROR_LOG`. |
| `POST $batch` write-back | HTTP 202, with **201** for each part | A part returns **400** with a message (e.g. *Vendor_Id is mandatory*). |

Batch handling:
- **One record per changeset.** Put each record in its own `<batchChangeSet>` (as in the samples). A bad record then fails alone and the rest is still saved.
- **Partial failures.** Do not raise an exception for the whole message when only some parts return 400. Log those parts in the MPL and continue.

SAP logging:
- Every record that SAP receives is logged in table **`ZOVL_MIX_LOG`**, together with the raw record. The SAP team can check it in SE16N.
- Results are stored in `ZOVL_MIX_VDET`, `ZOVL_MIX_VCLS`, `ZOVL_MIX_VBNK`, `ZOVL_MIX_SELLER`, `ZOVL_MIX_FU` and `ZOVL_MIX_FUST`.

M1xchange errors:
- These are business results, not technical failures. Post them back to SAP like any other response.
- The error codes are listed in PDF section 7.

## 6. Test plan

| TC | Interface | Test | Expected |
|---|---|---|---|
| 01 | all | `GET $metadata` of the 4 services | 200, entity sets as in section 3 |
| 02 | 1 | `GET VendorPanSet?$top=5` | 200, PANs returned |
| 03 | 1 | `POST $batch` with `VENDET_*_batch.xml` | 202, parts 201. Data in `ZOVL_MIX_VDET/VCLS/VBNK`. |
| 04 | 1 | End-to-end with 2 PANs from the PDF sample | M1x response stored in SAP |
| 05 | 2 | `GET VendorOnboardSet?$filter=Data_Check eq 'OK'` | 200, complete vendors only |
| 06 | 2 | `POST $batch` with `VENONB_VendorOnboardStatSet_batch.xml` | 202/201, Seller_Id in `ZOVL_MIX_SELLER` |
| 07 | 2 | Re-read (TC05) after TC06 | Vendor from TC06 no longer returned |
| 08 | 3 | `GET InvoiceInitSet` (after TC06, for a vendor with an open INR invoice) | 200, invoice rows with `FU_Group` |
| 09 | 3 | End-to-end: group, call M1x, write back | `ZOVL_MIX_FU` filled. Invoice not returned again. |
| 10 | 3 | M1x returns `M1_0003` Duplicate | stored with error. Invoice not returned again. |
| 11 | 4 | `GET InvStatusQuerySet` | FUs from TC09 |
| 12 | 4 | End-to-end status query and write-back | `ZOVL_MIX_FUST` filled, `ZOVL_MIX_FU-LAST_STATUS` updated |
| 13 | all | Write-back with a missing key (e.g. no `Vendor_Id`) | That part returns 400, other parts 201 |

SAP-only testing: the SAP side can be tested without M1xchange. Post the sample files from section 7 with Postman or the CPI test tool.

## 7. Attachments

| File | Use |
|---|---|
| `VENDET_VendorDetailSet_batch.xml` | Write-back sample, Vendor Details |
| `VENDET_VendorClassSet_batch.xml` | Write-back sample, MSME classification |
| `VENDET_VendorBankSet_batch.xml` | Write-back sample, bank details |
| `VENONB_VendorOnboardStatSet_batch.xml` | Write-back sample, Onboarding result |
| `INVINI_FactoringUnitStatSet_batch.xml` | Write-back sample, Factoring Unit result |
| `INVSTAT_InvStatusResultSet_batch.xml` | Write-back sample, Invoice Status |
| M1xchange PDF v1.0 | M1xchange API specification (JSON formats, error codes, statuses) |

## 8. Open items

| # | Item | Owner |
|---|---|---|
| 1 | SAP host, port, client and technical user for CPI | OVL Basis |
| 2 | M1xchange UAT API key for OVL | M1xchange / OVL |
| 3 | Firewall 103.25.172.132:8473 (both directions) | OVL Network |
| 4 | Confirm Invoice Initiation URL path (`/hpcl/...` in PDF) for OVL | M1xchange |
| 5 | Confirm `Payment_Method` value (`Discounting` / `Direct Payment`) | OVL Finance |
