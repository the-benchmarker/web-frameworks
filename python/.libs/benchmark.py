"""Shared v2 benchmark scenario logic for Python frameworks.

Each framework maps invalid input (None) to the appropriate HTTP status:
  - None from validate_* functions  -> HTTP 400
  - None from media type checks     -> HTTP 415

See SCENARIO.md (v2 six-route scenario) for the full contract.
"""

from __future__ import annotations

import hashlib
import json
import re
from decimal import Decimal, InvalidOperation
from typing import Any, Never

# ---------------------------------------------------------------------------
# Constants
# ---------------------------------------------------------------------------

ITEM_COUNT = 100
MAX_ITEM_ID = 1_000_000
ID_LEN = 8
SEED_LEN = 8

# ---------------------------------------------------------------------------
# Validation patterns
# ---------------------------------------------------------------------------

_ID_PATTERN = re.compile(r"^[0-9]{8}$")
_SEED_PATTERN = re.compile(r"^[a-z]{8}$")

# RFC 2046 boundary: 1-70 characters of bchars, not ending in a space.
_BOUNDARY = re.compile(rb"[0-9A-Za-z'()+_,./:=? -]{1,70}")

# Accepted JSON media types (exact match after lowercasing).
JSON_TYPES = frozenset({
    "application/json",
    "text/x-json",
    "application/jsonrequest",
})

# ---------------------------------------------------------------------------
# Media type helpers
# ---------------------------------------------------------------------------

def media_type(content_type: str | None) -> str:
    """Extract the lowercase media type (before any ';') from a Content-Type header."""
    if not content_type:
        return ""
    return content_type.partition(";")[0].strip().lower()


def is_json_media_type(mt: str) -> bool:
    """Check if a media type is JSON (standard, alias, or +json suffix)."""
    if mt in JSON_TYPES:
        return True
    # Structured syntax suffix: type/subtype+json (RFC 6839).
    # The '+json' suffix is literal; the subtype may itself contain '+'.
    if mt.endswith("+json"):
        base = mt[:-5]  # strip '+json'
        parts = base.split("/")
        if len(parts) == 2 and parts[0] and parts[1]:
            return True
    return False


def is_multipart_form_data(mt: str) -> bool:
    """Check if a media type is multipart/form-data."""
    return mt == "multipart/form-data"


# ---------------------------------------------------------------------------
# Route 2: Dynamic routing — GET /user/{id}
# ---------------------------------------------------------------------------

def validate_user_id(user_id: str) -> dict[str, str] | None:
    """Validate an 8-digit user ID. Returns {"id": ...} or None if invalid."""
    if not _ID_PATTERN.fullmatch(user_id):
        return None
    return {"id": user_id}


# ---------------------------------------------------------------------------
# Route 4: JSON serialization — GET /serialization?seed=xxxxxxxx
# ---------------------------------------------------------------------------

def validate_seed(seed: str | None) -> str | None:
    """Validate an 8-lowercase-letter seed. Returns the seed or None if invalid."""
    if seed is None or not _SEED_PATTERN.fullmatch(seed):
        return None
    return seed


def build_serialization(seed: str) -> list[dict[str, str]]:
    """Build the 100-item serialization array for a validated seed."""
    return [{"seed": seed} for _ in range(ITEM_COUNT)]


def parse_serialization_query(query: Any) -> list[dict[str, str]] | None:
    """Parse and validate the serialization query string.

    Handles various framework query object formats:
    - MultiDict with .multi_items() or .getlist()
    - dict with string values
    - dict with list values (Tornado-style: {key: [value]})
    - dict with bytes values
    - Bottle FormsDict (dict subclass)
    Returns the 100-item array or None if invalid.
    """
    try:
        # Try multi_items() first (Werkzeug/Flask MultiDict)
        if hasattr(query, "multi_items"):
            raw_items = list(query.multi_items())
        # Try getlist() (some frameworks)
        elif hasattr(query, "getlist"):
            keys = list(query.keys()) if hasattr(query, "keys") else []
            raw_items = []
            for k in keys:
                for v in query.getlist(k):
                    raw_items.append((k, v))
        # Fall back to .items()
        elif hasattr(query, "items"):
            raw_items = list(query.items())
        # Fall back to plain iteration (Molten MultiDict, etc.)
        else:
            raw_items = list(query)
    except Exception:
        return None

    # Normalize: flatten list values, decode bytes
    normalized = []
    for k, v in raw_items:
        if isinstance(k, bytes):
            k = k.decode("utf-8", errors="replace")
        if isinstance(v, (list, tuple)):
            for single_v in v:
                if isinstance(single_v, bytes):
                    single_v = single_v.decode("utf-8", errors="replace")
                normalized.append((k, single_v))
        else:
            if isinstance(v, bytes):
                v = v.decode("utf-8", errors="replace")
            normalized.append((k, v))

    if len(normalized) != 1:
        return None
    key, value = normalized[0]
    if key != "seed":
        return None
    seed = validate_seed(value)
    if seed is None:
        return None
    return build_serialization(seed)


def serialization_response(seed: str | None, param_count: int = 1) -> list[dict[str, str]] | None:
    """Build serialization response from a pre-extracted seed value.

    Framework handlers extract the seed using their own query API,
    then call this with the seed string and the total parameter count.
    Returns the 100-item array or None if invalid.
    """
    if param_count != 1:
        return None
    validated = validate_seed(seed)
    if validated is None:
        return None
    return build_serialization(validated)


# ---------------------------------------------------------------------------
# Route 5: JSON deserialization — POST /deserialization
# ---------------------------------------------------------------------------

def _reject_constant(value: str) -> Never:
    """Reject NaN and infinities, which are invalid in JSON."""
    raise ValueError(value)


def validate_deserialization(body: bytes) -> dict[str, int] | None:
    """Parse and validate the deserialization JSON body.

    Returns {"count": 100, "checksum": N} or None if invalid.
    """
    if not body:
        return None
    try:
        data = json.loads(
            body,
            parse_float=Decimal,
            parse_constant=_reject_constant,
        )
    except (ValueError, InvalidOperation, RecursionError):
        return None

    items = data.get("items") if isinstance(data, dict) else None
    if not isinstance(items, list) or len(items) != ITEM_COUNT:
        return None

    checksum = 0
    for item in items:
        value = item.get("id") if isinstance(item, dict) else None
        # Exclude JSON booleans because bool is a subclass of int.
        if isinstance(value, bool) or not isinstance(value, (int, Decimal)):
            return None
        if not 0 <= value <= MAX_ITEM_ID:
            return None
        item_id = int(value)
        if value != item_id:
            return None
        checksum += item_id

    return {"count": ITEM_COUNT, "checksum": checksum}


# ---------------------------------------------------------------------------
# Route 6: Multipart upload — POST /upload
# ---------------------------------------------------------------------------

def validate_boundary(content_type: str) -> bytes | None:
    """Extract and validate the multipart boundary from Content-Type.

    Returns the boundary as bytes, or None if missing/invalid.
    """
    match = re.search(r'boundary=(?:"([^"]*)"|([^;]*))', content_type)
    if not match:
        return None
    boundary = (match[1] or match[2] or "").encode()
    if not _BOUNDARY.fullmatch(boundary) or boundary.endswith(b" "):
        return None
    return boundary


class UploadResult:
    """The v2 upload response, computed in one pass over the file."""

    __slots__ = ("first_byte", "last_byte", "checksum")

    def __init__(self, data: bytes) -> None:
        self.first_byte: int | None = data[0] if data else None
        self.last_byte: int | None = data[-1] if data else None
        self.checksum: str = hashlib.sha256(data).hexdigest()

    def to_dict(self) -> dict[str, Any]:
        return {
            "first_byte": self.first_byte,
            "last_byte": self.last_byte,
            "checksum": self.checksum,
        }


def compute_upload(data: bytes) -> dict[str, Any]:
    """Compute the upload response from file bytes."""
    return UploadResult(data).to_dict()


def parse_multipart_file(body: bytes, boundary: bytes) -> bytes | None:
    """Extract the single file part named 'file' from a multipart body.

    Returns the file content bytes, or None if the body does not contain
    exactly one file part named 'file' with a non-empty filename.

    This is a minimal parser for the v2 benchmark contract. It splits on
    the boundary delimiter and scans each part for the expected headers.
    Framework-specific multipart libraries should be preferred when available;
    this exists for frameworks where raw-body parsing is simpler.
    """
    delimiter = b"--" + boundary
    # Delimiters are CRLF-prefixed (RFC 2046 section 5.1.1); only the opening
    # delimiter starts the body without a leading CRLF. Splitting on the
    # CRLF-prefixed delimiter keeps boundary-like byte sequences inside file
    # data intact, and leaves each part's data without a trailing CRLF.
    segments = body.split(b"\r\n" + delimiter)
    if not segments[0].startswith(delimiter):
        # Malformed body: no opening delimiter.
        return None
    segments[0] = segments[0][len(delimiter):]

    file_data = None
    file_count = 0
    for part in segments:
        # The closing delimiter leaves a "--" remainder; it is not a part.
        if part.startswith(b"--"):
            break
        # Each part begins with the CRLF that followed its delimiter.
        if part.startswith(b"\r\n"):
            part = part[2:]
        if b'name="file"' in part and b'filename="' in part:
            fn_start = part.find(b'filename="') + 10
            fn_end = part.find(b'"', fn_start)
            if fn_end > fn_start:  # non-empty filename
                file_count += 1
                if file_count == 1:
                    header_end = part.find(b"\r\n\r\n")
                    if header_end >= 0:
                        file_data = part[header_end + 4:]
    if file_count != 1 or file_data is None:
        return None
    return file_data


# ---------------------------------------------------------------------------
# JSON response helper
# ---------------------------------------------------------------------------

def json_dumps(obj: Any) -> bytes:
    """Serialize to compact JSON bytes."""
    return json.dumps(obj, separators=(",", ":")).encode()
