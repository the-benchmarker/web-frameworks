"""V2 migration."""

import hashlib, json, re
from decimal import Decimal, InvalidOperation
from typing import Never
JSON_TYPES = {"application/json", "text/x-json", "application/jsonrequest"}
JSON_SUFFIX = re.compile(r"[!#$%&'*+.^_`|~0-9a-z-]+/[!#$%&'*+.^_`|~0-9a-z-]+\+json")
def _mt(ct): return ct.partition(";")[0].strip().lower()
def _rc(v): raise ValueError(v)
def _vi(data):
    items = data.get("items") if isinstance(data, dict) else None
    if not isinstance(items, list) or len(items) != 100: return None
    cs = 0
    for item in items:
        v = item.get("id") if isinstance(item, dict) else None
        if isinstance(v, bool) or not isinstance(v, (int, Decimal)): return None
        if not 0 <= v <= 1_000_000: return None
        iv = int(v)
        if v != iv: return None
        cs += iv
    return (len(items), cs)

# TODO: Implement 6 routes using framework API
