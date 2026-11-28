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
    facts = dict(summary_kg=s, detail_kg=d, receipt_kg=r, recorded_balance_A_kg=end_a,
                 recorded_balance_E_kg=end[0] if len(end) == 1 else None,
                 reported_picking_values=";".join(f"{x[1]}kg/{x[2]}%" for x in e["reported_pair"]),
                 return_recorded=";".join(sorted(ret)))
    if not summary or not detail:
        return None, None, "Q_投料分项不足", facts
    # A missing final A is usable only if three sources of whole-batch input
    # agree, the form specifies no returns, and total E and the reported rate agree.
    if not A:
        if summary == detail == receipts and ret == {"否"} and len(during) == len(e["reject_E"]) == 1:
            if s > 0 and (100 * during[0] / s).quantize(Decimal(".01"), rounding=ROUND_HALF_UP) == Decimal(e["reported_pair"][0][2]):
                return s, during[0], "三处投料一致_收粉A缺栏", facts
        return None, None, "Q_整批分母不足", facts
    if len(A) != 1 or end_a <= 0:
        return None, None, "Q_收粉A不唯一或非正", facts
    method = "汇总_明细_A一致"
    if summary != detail or s != end_a:
        if detail and detail == receipts and d == end_a and ret == {"否"} and (
                {k: 2 * v for k, v in detail.items()} == summary):
            method = "汇总恰为两倍_逐笔与领取及A一致"
        else:
            suffix = "退料量未闭合" if ret == {"是"} else "投料汇总与收粉A不一致"
            return None, None, f"Q_{suffix}", facts
    if len(end) != 1 or not during or end[0] < 0 or end[0] > end_a:
        return None, None, "Q_整批剔除量不足", facts
    if sum(during) != end[0]:
        return None, None, "Q_挑选剔除分项与收粉E冲突", facts
    if len(during) > 1:
        method += "_多段E闭合"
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
