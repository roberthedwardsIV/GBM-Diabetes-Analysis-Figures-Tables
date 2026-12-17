# Post-diagnosis insulin dose review

This file describes the December 7 review in the public workbook. See the [December 17 clinical review](../Code/Revision_1/cohort_review.md#december-17-clinical-review) for updated counts from the restricted study data.

The CSV identifies the 30 original Excel rows returned for chart review in December 2026. Row numbers refer to Sheet1 of Diabetics.xlsx at commit c2dee5c, including the header as row 1. The chart-review workbook and revised narratives are held separately by the study team. The published narrative and insulin start/end columns contain the earlier abstraction.

Each CSV row includes the previous and returned cumulative units, the total reconstructed from the revised dosing summary, and the review decision. An explicit daily rate covers both dates of a documented course. An interval total counts once. A missing reconstructed total indicates that the chronology needs clarification.

In Diabetics.xlsx, Documented_Post_Dx_Insulin_Days counts distinct calendar dates with documented insulin exposure after diagnosis (including diagnosis day) and within follow-up. Concurrent insulins count once per day. A prescribed daily course contributes its documented dates; outpatient adherence has not been independently verified. Average_Daily_Ins_Dose for reviewed users equals Cumulative_Ins_Dose divided by this count. Verified nonusers have zero units and zero treatment days, with zero dose assigned separately for the comparison.

- **reviewed** — all 30 returned records passed the cumulative-dose arithmetic and exposure-window checks after the December 7 follow-up.
- **pending denominator** — 34 documented users outside the returned file retain their previous cumulative value. Their daily dose is missing pending review under the common treatment-day definition.
- **unavailable** — 56 post-diagnosis users have no documented dose. **nonuse** identifies 22 verified nonusers.

For original rows 91, 101 and 110, revised death dates imply 8.7, 19.1 and 2.7 survival months, respectively, using days from diagnosis divided by 30 and rounded to one decimal. The superseded public Death_Date cells are blank; the study team retains the revised exact dates.

For original row 92, the second scan interval now contains 48 units over 54 days (0.89 units/day). The four intervals total 1,338 units versus 1,384 overall. The corresponding imaging workbook entries are Sheet1!F98:H98.

Figure 6 is deferred while documented users have pending review. The existing published figures are historical. Using treatment days addresses the original denominator problem. An exposure measured across follow-up still requires attention to timing and selection in a survival analysis.
