"""Verify common-scope masses in structured evidence transcribed from source forms."""
from collections import defaultdict
from decimal import Decimal, ROUND_HALF_UP


def sum_by_lot(rows, lot_index):
    totals = defaultdict(Decimal)
    for row in rows:
        totals[row[lot_index]] += Decimal(row[-1])
    return dict(totals)


def classify(e):
    """Return eligible A and E from co-scoped original-form arithmetic."""
    summary = sum_by_lot(e["input_summary"], 1)
    detail = sum_by_lot(e["input_detail"], 2)
    receipts = sum_by_lot(e["picking_receipts"], 1)
    s, d, r = (sum(x.values(), Decimal(0)) if x else None for x in (summary, detail, receipts))
    A = [Decimal(x[1]) for x in e["balance_A"]]
    end_a = A[0] if len(A) == 1 else None
    during = [Decimal(x[1]) for x in e["reported_pair"]]
    end = [Decimal(x[1]) for x in e["balance_E"]]
    ret = {x[1] for x in e["return_flag"]}
    if not ret.issubset({"yes", "no"}):
        raise ValueError("Normalize recorded material returns to 'yes' or 'no'")
    facts = dict(summary_kg=s, detail_kg=d, receipt_kg=r, recorded_balance_A_kg=end_a,
                 recorded_balance_E_kg=end[0] if len(end) == 1 else None,
                 reported_picking_values=";".join(f"{x[1]}kg/{x[2]}%" for x in e["reported_pair"]),
                 return_recorded=";".join(sorted(ret)))
    if not summary or not detail:
        return None, None, "missing_itemized_input", facts
    # A missing final A is usable only if three sources of whole-batch input
    # agree, the form specifies no returns, and total E and the reported rate agree.
    if not A:
        if summary == detail == receipts and ret == {"no"} and len(during) == len(e["reject_E"]) == 1:
            if s > 0 and (100 * during[0] / s).quantize(Decimal(".01"), rounding=ROUND_HALF_UP) == Decimal(e["reported_pair"][0][2]):
                return s, during[0], "three_inputs_agree_final_input_missing", facts
        return None, None, "missing_whole_lot_denominator", facts
    if len(A) != 1 or end_a <= 0:
        return None, None, "invalid_final_input", facts
    method = "summary_details_and_final_input_agree"
    if summary != detail or s != end_a:
        if detail and detail == receipts and d == end_a and ret == {"no"} and (
                {k: 2 * v for k, v in detail.items()} == summary):
            method = "doubled_summary_reconciled_to_details_receipts_and_final_input"
        else:
            suffix = "unreconciled_return" if ret == {"yes"} else "input_summary_disagrees_with_final_input"
            return None, None, suffix, facts
    if len(end) != 1 or not during or end[0] < 0 or end[0] > end_a:
        return None, None, "invalid_whole_lot_discard_mass", facts
    if sum(during) != end[0]:
        return None, None, "discard_components_disagree_with_final_mass", facts
    if len(during) > 1:
        method += "_summed_discard_components"
    return end_a, end[0], method, facts


def verified_rate_percent(documents):
    """Input is the list of identity-checked source documents for one lot."""
    fields = ("balance_A", "balance_E", "reject_E", "reported_pair",
              "input_summary", "input_detail", "return_flag")
    matched = [d for d in documents if d.get("evidence", {}).get("yam_document")
               and d["evidence"]["identity_pages"]]
    pdf = [d["evidence"] for d in matched if d["kind"] == ".pdf"]
    sheets = [d["evidence"] for d in matched if d["kind"] == ".xlsx"]
    if not pdf or not sheets:
        return None, "missing corroborating form"
    reference = pdf[0]
    if any(doc[key] != reference[key] for doc in pdf + sheets for key in fields):
        return None, "discordant source evidence"
    mass, discarded, reason, _ = classify(reference)
    if mass is None:
        return None, reason
    if any(classify(doc)[:3] != (mass, discarded, reason) for doc in sheets):
        return None, "discordant charge reconciliation"
    return 100 * discarded / mass, reason

def link_verified_rates(source_lots, rates_by_lot):
    """Return the equal-lot mean only when every linked lot has a verified rate."""
    lots = list(source_lots)
    if len(lots) != len(set(lots)):
        raise ValueError("Duplicate source lot in a finished batch")
    values = [rates_by_lot.get(lot) for lot in lots]
    if not values or any(value is None for value in values):
        return None
    return sum(values) / len(values)
