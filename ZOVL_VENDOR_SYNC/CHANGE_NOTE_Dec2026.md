# ZOVL_VENDOR_SYNC_SRV – change Dec 2026 (single bank, reduced response)

This change comes from the e-mail *RE: Travel booking for OVL* (P. Wadhwa, after the meeting with SP Yadav, Dec 2026).
The baseline is branch `claude/charming-brahmagupta-p5m5r1`. Interface OVL-INT-VEN-001, Employee Vendor sync from ONGC to OVL.

## Changes

| # | Requirement | Object | Change |
|---|---|---|---|
| 1 | One employee vendor has only **one active bank account**, so the request carries a single Bank | `ZCL_ZOVL_VENDOR_SYNC_MPC` | Association `Vendor_Bank` cardinality changed from **0..n** to **0..1**. `$metadata`, and the XSD CPI generates from it, now allow exactly one `Bank` under `ToBank`. |
| | | `ZCL_ZOVL_VENDOR_SYNC_DPC` | Deep structure `TOBANK` is now one structure (`TY_BANK`) instead of a table. |
| | | `ZCL_OVL_VENDOR_SYNC` | `VALIDATE` raises an error if more than one bank is passed. |
| | | `ZOVL_VENDOR_SYNC_SRV.xsd` | `Bank` changed to maxOccurs = 1. The `link` node is not used. |
| 2 | The response shows only `J_1IPANNO`, `MESSAGE`, `STATUS`, `SORTL`, `ANRED` | `ZCL_ZOVL_VENDOR_SYNC_DPC` | New method `BUILD_RESPONSE`. The 201 response fills only these 5 fields plus the key `LIFNR`. Company code and bank rows are no longer echoed. |
| | | `ZOVL_VENDOR_SYNC_Response.xsd` (new) | Target structure for the CPI → PO response mapping, with only these 5 fields. |

## Points to note

- **The response mapping in CPI is still needed.** OData V2 always returns every property of the entity type: the other fields come back as empty tags, and `LIFNR` stays because it is the key. CPI maps only the 5 fields into the PI/PO response (`ZOVL_VENDOR_SYNC_Response.xsd`, sample `Sample_Response_to_PO.xml`).
- **Errors are unchanged.** They come back as HTTP 400 with the message and nothing is saved.
- **ONGC sender: one bank only.** Whatever program builds the payload on the ONGC side (SP Yadav's program, or `ZFI_ONGC_OVL_VENDOR_SYNC`) must now send exactly one bank: the active account. Two or more banks are rejected with *"Only one bank account per employee vendor is allowed"*.
- **Bank account change (open).** When an existing OVL vendor gets a different account, the new account is **added** in OVL and the old one stays. If OVL must keep only one account, removing the old one has to be agreed with OVL Finance (deletion can be blocked by open items).

## Deployment (OVL)

1. Import `ZOVL_VENDOR_SYNC_abapGit.zip` (abapGit standalone → Import zip → Pull), or paste the 3 classes in SE24. Then activate.
2. Run `/IWBEP/CACHE_CLEANUP` and `/IWFND/CACHE_CLEANUP`. In `/IWFND/MAINT_SERVICE`, select `ZOVL_VENDOR_SYNC_SRV` → **Load Metadata**.
3. Check `$metadata`. The association `Vendor_Bank` must show `Multiplicity="0..1"` on the Bank end.
4. **CPI:** re-import the metadata in the OData receiver and regenerate the XSD. Adjust the request mapping (single `Bank`) and the response mapping (5 fields).
5. **Test:** post `Sample_Request_single_bank.xml`. Expect HTTP 201 with the 5 fields filled; CPI returns `Sample_Response_to_PO.xml` to PO.
