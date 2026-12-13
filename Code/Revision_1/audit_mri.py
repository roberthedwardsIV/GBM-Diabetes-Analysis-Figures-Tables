"""Audit the posted MRI inputs. Run from the repository root with openpyxl."""

from collections import defaultdict
from datetime import datetime
from itertools import pairwise
from math import isclose
from pathlib import Path
import re

from openpyxl import load_workbook

data = Path("Data")
patients = load_workbook(data / "Diabetics.xlsx").active
mri_path = data / "Updated Tumor Velocities.xlsx"
formulas = load_workbook(mri_path).active
cached = load_workbook(mri_path, data_only=True).active


def is_positive(value):
    return isinstance(value, (int, float)) and value > 0


def same_value(left, right):
    try:
        return isclose(float(left), float(right), abs_tol=1e-6)
    except (ValueError, TypeError):
        return left.strip() == str(right).strip()


# Candidate links require the same resection and baseline scan dates. Check the
# available measurements and doses in scan order before counting a match.
patient_scans = {}
date_keys = defaultdict(list)
for row in range(2, patients.max_row + 1):
    scan_dates = re.findall(r"\d{1,2}/\d{1,2}/\d{4}", str(patients[f"AK{row}"].value))
    if scan_dates:
        dates = [datetime.strptime(value, "%m/%d/%Y") for value in scan_dates]
        patient_scans[row] = dates
        date_keys[(patients[f"AJ{row}"].value, dates[0])].append(row)

flagged = {row for row in range(2, patients.max_row + 1)
           if patients[f"AI{row}"].value == 1}
print(f"Flagged eligible patients: {len(flagged)}")
print("Flagged eligible with post-diagnosis use and documented dosing:",
      sum(patients[f"T{row}"].value == patients[f"R{row}"].value == 1 for row in flagged))

anchors = [row for row in range(2, cached.max_row + 1)
           if isinstance(cached[f"C{row}"].value, datetime)]
print(f"Scan blocks: {len(anchors)}")
print(f"Scan rows (including baseline): {cached.max_row - 1}")
linked = set()
for first, end in pairwise(anchors + [cached.max_row + 1]):
    candidates = date_keys[(cached[f"A{first}"].value, cached[f"C{first}"].value)]
    if len(candidates) != 1:
        print(f"Scan block at row {first}: {len(candidates)} date matches")
        continue
    row = candidates[0]
    n_scans = end - first
    agreement = len(patient_scans[row]) == n_scans
    for patient_col, mri_col in (("AL", "D"), ("AM", "E"), ("AO", "G")):
        values = str(patients[f"{patient_col}{row}"].value).splitlines()
        agreement &= len(values) == n_scans and all(
            same_value(value, cached[f"{mri_col}{idx}"].value)
            for value, idx in zip(values, range(first, end))
        )
    if agreement:
        linked.add(row)
    if not agreement or row not in flagged:
        print(f"Scan block at row {first} matches dates for diabetes row {row}. "
              f"Eligibility flag: {patients[f'AI{row}'].value}. "
              f"Measurements and cumulative interval doses agree: {agreement}.")

print(f"Linked and flagged: {len(linked & flagged)}")
print(f"Linked and unflagged: {len(linked - flagged)}")
print(f"Flagged without a verified link: {len(flagged - linked)}")

for column in "FHIJ":
    cells = [cell for cell in formulas[column][1:] if cell.data_type == "f"]
    missing = sum(cached[cell.coordinate].value is None for cell in cells)
    print(f"Column {column}: {missing} missing cached values in {len(cells)} formulas")
print("F formulas referencing tumor measurements (D):",
      sum(cell.data_type == "f" and bool(re.search(r"\bD\d+", cell.value))
          for cell in formulas["F"][1:]))
print("H formulas referencing their own cell:",
      sum(cell.data_type == "f" and bool(re.search(rf"\bH{cell.row}\b", cell.value))
          for cell in formulas["H"][1:]))

positive = [cell.row for cell in cached["G"][1:] if is_positive(cell.value)]
print(f"Rows with positive interval dose: {len(positive)}")
for column in "FHIJ":
    count = sum(isinstance(cached[f"{column}{row}"].value, (int, float)) for row in positive)
    print(f"Column {column}: {count} numeric values among positive-dose rows")
