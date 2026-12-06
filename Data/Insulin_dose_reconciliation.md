# Post-diagnosis insulin dose review

The CSV identifies the 30 original Excel rows returned for chart review in December 2026. Row numbers refer to Sheet1 of Diabetics.xlsx at commit c2dee5c, including the header as row 1. The chart-review workbook and revised narratives are held separately by the study team. The published narrative and insulin start/end columns contain the earlier abstraction.

Each CSV row includes the previous and returned cumulative units, the total reconstructed from the revised dosing summary, and the review decision. An explicit daily rate covers both dates of a documented course. An interval total counts once. A missing reconstructed total indicates that the chronology needs clarification.

In Diabetics.xlsx, Documented_Post_Dx_Insulin_Days counts distinct calendar dates with documented insulin exposure after diagnosis (including diagnosis day) and within follow-up. Concurrent insulins count once per day. A prescribed daily course contributes its documented dates; outpatient adherence has not been independently verified. Average_Daily_Ins_Dose for reviewed users equals Cumulative_Ins_Dose divided by this count. Verified nonusers have zero units and zero treatment days, with zero dose assigned separately for the comparison.

- **reviewed** — 23 returned records passed the dose and timing checks.
- **pending** with a reason — seven returned records require adjudication. Their analysis dose fields are missing. Row 101 contains an invalid date; rows 115 and 127 have different totals; rows 86, 91 and 142 have entries outside follow-up; row 92 has a scan subtotal above the returned total.
- **pending denominator** — 34 documented users outside the returned file retain their previous cumulative value. Their daily dose is missing pending review under the common treatment-day definition.
- **unavailable** — 56 post-diagnosis users have no documented dose. **nonuse** identifies 22 verified nonusers.

For original rows 101 and 110, revised death dates imply 19.1 and 2.7 survival months, respectively, using days from diagnosis divided by 30 and rounded to one decimal. The superseded public Death_Date cells are blank; the study team retains the revised exact dates.

Figure 6 is deferred while documented users have pending review. The existing published figures are historical. Using treatment days addresses the original denominator problem. An exposure measured across follow-up still requires attention to timing and selection in a survival analysis.
