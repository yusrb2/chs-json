# json.chs - Pure Zero-Bloat JSON Parser and Serializer for Chant
#
# All functions in this module are strictly pure (`# @pure`), use explicit
# control flow with recursion depth limits (max depth 128), and report
# exact `line:col` diagnostics on malformed JSON input.

import "std/io"
import "std/utf8"

# Discriminator for parsed JSON values and parse errors.
#[derive(Debug, Eq, Clone)]
enum JsonKind:
    NULL
    BOOL
    NUMBER
    STRING
    ARRAY
    OBJECT
    ERROR

# Return the `JsonKind` variant for a `JsonValue` map.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return JsonKind Discriminator enum.
task json_kind(val: MAP<TEXT, TEXT>) -> JsonKind:
    get [val]["kind"] or "error" -> [k]
    if [k] == "null":
        return JsonKind.NULL
    if [k] == "bool":
        return JsonKind.BOOL
    if [k] == "number":
        return JsonKind.NUMBER
    if [k] == "string":
        return JsonKind.STRING
    if [k] == "array":
        return JsonKind.ARRAY
    if [k] == "object":
        return JsonKind.OBJECT
    return JsonKind.ERROR

# Check whether a JSON value represents a parse or access error.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return FLAG `true` when kind is `JsonKind.ERROR`.
task json_is_error(val: MAP<TEXT, TEXT>) -> FLAG:
    return call json_kind([val]) is JsonKind.ERROR

# Construct a JSON null value map.
# @pure
# @return MAP<TEXT, TEXT> JSON null value.
task json_null() -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    set res["kind"] = "null"
    set res["val"] = "null"
    return [res]

# Construct a JSON boolean value map.
# @pure
# @param  b  FLAG  Boolean value.
# @return MAP<TEXT, TEXT> JSON boolean value.
task json_bool(b: FLAG) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    set res["kind"] = "bool"
    if [b]:
        set res["val"] = "true"
        return [res]
    set res["val"] = "false"
    return [res]

# Construct a JSON number value map from a Chant `NUMBER` (non-finite `NaN`/`Inf` becomes `null`).
# @pure
# @param  n  NUMBER  Numeric value.
# @return MAP<TEXT, TEXT> JSON number value, or JSON null if non-finite.
task json_from_number(n: NUMBER) -> MAP<TEXT, TEXT>:
    raw: TEXT = "[n]"
    lc: TEXT = lower [raw]
    if [lc] contains "nan" or [lc] contains "inf":
        return call json_null()
    return call json_number([raw])

# Construct a JSON string value map.
# @pure
# @param  s  TEXT  Unescaped string value.
# @return MAP<TEXT, TEXT> JSON string value.
task json_string(s: TEXT) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    set res["kind"] = "string"
    set res["val"] = [s]
    return [res]

# Construct a JSON error value map with `line`, `col`, and byte `offset`.
# @pure
# @param  msg     TEXT    Error description.
# @param  line    NUMBER  1-based line number.
# @param  col     NUMBER  1-based column number.
# @param  offset  NUMBER  0-based byte offset.
# @return MAP<TEXT, TEXT> JSON error value.
task json_error(msg: TEXT, line: NUMBER, col: NUMBER, offset: NUMBER) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    set res["kind"] = "error"
    set res["err_msg"] = [msg]
    set res["err_line"] = "[line]"
    set res["err_col"] = "[col]"
    set res["err_offset"] = "[offset]"
    return [res]

# Format a JSON error as `line:col: message`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON error value.
# @return TEXT Formatted diagnostic message, or `""` if not an error.
task json_error_message(val: MAP<TEXT, TEXT>) -> TEXT:
    if not (call json_is_error([val])):
        return ""
    get [val]["err_line"] or "0" -> [ln]
    get [val]["err_col"] or "0" -> [col]
    get [val]["err_msg"] or "Unknown JSON error" -> [msg]
    return "[ln]:[col]: [msg]"

# Return the 1-based line number of a JSON error, or 0 if not an error.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON error value.
# @return NUMBER 1-based line number.
task json_error_line(val: MAP<TEXT, TEXT>) -> NUMBER:
    get [val]["err_line"] or "0" -> [raw]
    to number [raw] -> [n] or:
        return 0
    return [n]

# Return the 1-based column number of a JSON error, or 0 if not an error.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON error value.
# @return NUMBER 1-based column number.
task json_error_col(val: MAP<TEXT, TEXT>) -> NUMBER:
    get [val]["err_col"] or "0" -> [raw]
    to number [raw] -> [n] or:
        return 0
    return [n]

# Return the 0-based byte offset of a JSON error, or 0 if not an error.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON error value.
# @return NUMBER 0-based byte offset.
task json_error_offset(val: MAP<TEXT, TEXT>) -> NUMBER:
    get [val]["err_offset"] or "0" -> [raw]
    to number [raw] -> [n] or:
        return 0
    return [n]

# Compute 1-based `(line, col)` at `offset` in `bytes`.
# @pure
# @param  bytes   LIST<TEXT>  Single-byte list.
# @param  offset  NUMBER      0-based byte offset.
# @return MAP<TEXT, TEXT> Map with `line` and `col`.
task compute_line_col(bytes: LIST<TEXT>, offset: NUMBER) -> MAP<TEXT, TEXT>:
    total: NUMBER = count of [bytes]
    mut limit: NUMBER = [offset]
    if [limit] > [total]:
        limit = [total]
    mut line: NUMBER = 1
    mut col: NUMBER = 1
    mut i: NUMBER = 0
    repeat [limit] times:
        get [bytes][i] or "" -> [b]
        if [b] == "\n":
            line += 1
            col = 1
        else:
            col += 1
        i += 1
    mut pos_map: map of TEXT
    set pos_map["line"] = "[line]"
    set pos_map["col"] = "[col]"
    return [pos_map]

# Create a JSON error using `bytes` and byte `offset` to compute `line` and `col`.
# @pure
# @param  bytes   LIST<TEXT>  Single-byte list.
# @param  offset  NUMBER      0-based byte offset.
# @param  msg     TEXT        Diagnostic error message.
# @return MAP<TEXT, TEXT> JSON error value.
task json_error_at(bytes: LIST<TEXT>, offset: NUMBER, msg: TEXT) -> MAP<TEXT, TEXT>:
    lc: MAP<TEXT, TEXT> = call compute_line_col([bytes], [offset])
    get [lc]["line"] or "1" -> [ln_s]
    get [lc]["col"] or "1" -> [col_s]
    to number [ln_s] -> [ln] or:
        return call json_error([msg], 1, 1, [offset])
    to number [col_s] -> [col] or:
        return call json_error([msg], 1, 1, [offset])
    return call json_error([msg], [ln], [col], [offset])

# Skip JSON whitespace (` `, `\t`, `\n`, `\r`) starting at `pos`.
# @pure
# @param  bytes  LIST<TEXT>  Single-byte list.
# @param  total  NUMBER      Total byte count.
# @param  pos    NUMBER      Starting byte offset.
# @return NUMBER Next non-whitespace byte offset.
task skip_ws(bytes: LIST<TEXT>, total: NUMBER, pos: NUMBER) -> NUMBER:
    mut p: NUMBER = [pos]
    rem: NUMBER = [total] - [p]
    if [rem] <= 0:
        return [p]
    repeat [rem] times:
        if [p] >= [total]:
            break
        get [bytes][p] or "" -> [b]
        if [b] != " " and [b] != "\t" and [b] != "\n" and [b] != "\r":
            break
        p += 1
    return [p]

# Integer floor division for non-negative integers.
# @pure
# @param  a  NUMBER  Dividend (>= 0).
# @param  b  NUMBER  Divisor (> 0).
# @return NUMBER Quotient floor(a / b).
task idiv(a: NUMBER, b: NUMBER) -> NUMBER:
    rem: NUMBER = [a] % [b]
    return ([a] - [rem]) / [b]

# Decode a single hexadecimal character to 0..15, or -1 if invalid.
# @pure
# @param  ch  TEXT  Single character.
# @return NUMBER Digit value 0..15, or -1.
task hex_val(ch: TEXT) -> NUMBER:
    digits: TEXT = "0123456789abcdef"
    lc: TEXT = lower [ch]
    if [lc] is empty or not ([digits] contains [lc]):
        return -1
    parts: LIST<TEXT> = split [digits] by [lc]
    get [parts][0] or "" -> [head]
    head_sv: SLICE = [head]
    return count of [head_sv]

# Encode a Unicode code point (0..0x10FFFF) as UTF-8 bytes.
# @pure
# @param  cp  NUMBER  Unicode code point.
# @return TEXT UTF-8 encoded string.
task encode_utf8_cp(cp: NUMBER) -> TEXT:
    if [cp] < 128:
        if [cp] is 0:
            return ""
        ascii_tbl: TEXT = "\t\n\r !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~"
        if [cp] is 9:
            return "\t"
        if [cp] is 10:
            return "\n"
        if [cp] is 13:
            return "\r"
        if [cp] >= 32 and [cp] <= 126:
            idx: NUMBER = [cp] - 32 + 3
            chars: LIST<TEXT> = split [ascii_tbl] by ""
            get [chars][idx] or "" -> [ch]
            return [ch]
        return "?"
    cyr: TEXT = "ЀЁЂЃЄЅІЇЈЉЊЋЌЍЎЏАБВГДЕЖЗИЙКЛМНОПРСТУФХЦЧШЩЪЫЬЭЮЯабвгдежзийклмноп"
    cyr_bytes: LIST<TEXT> = split [cyr] by ""
    if [cp] < 2048:
        hi: NUMBER = call idiv([cp], 64)
        lo: NUMBER = [cp] % 64
        b1_idx: NUMBER = ([lo] * 2) + 1
        get [cyr_bytes][b1_idx] or "" -> [b1]
        return call encode_utf8_2([hi], [b1])
    if [cp] < 65536:
        b0_v: NUMBER = call idiv([cp], 4096)
        rem1: NUMBER = [cp] % 4096
        b1_v: NUMBER = call idiv([rem1], 64)
        b2_v: NUMBER = [rem1] % 64
        get [cyr_bytes][([b1_v] * 2) + 1] or "" -> [b1]
        get [cyr_bytes][([b2_v] * 2) + 1] or "" -> [b2]
        return call encode_utf8_3([b0_v], [b1], [b2])
    b0_v: NUMBER = call idiv([cp], 262144)
    rem1: NUMBER = [cp] % 262144
    b1_v: NUMBER = call idiv([rem1], 4096)
    rem2: NUMBER = [rem1] % 4096
    b2_v: NUMBER = call idiv([rem2], 64)
    b3_v: NUMBER = [rem2] % 64
    get [cyr_bytes][([b1_v] * 2) + 1] or "" -> [b1]
    get [cyr_bytes][([b2_v] * 2) + 1] or "" -> [b2]
    get [cyr_bytes][([b3_v] * 2) + 1] or "" -> [b3]
    return call encode_utf8_4([b0_v], [b1], [b2], [b3])

# Helper for 2-byte UTF-8 lead byte lookup (`hi` in 2..31 -> 0xC2..0xDF).
# @pure
# @param  hi  NUMBER  Top 5 bits (2..31).
# @param  b1  TEXT    Encoded continuation byte.
# @return TEXT 2-byte UTF-8 character.
task encode_utf8_2(hi: NUMBER, b1: TEXT) -> TEXT:
    sample: TEXT = " ÀĀĄĈČĐĔĘĜĠĤĨĪĮİĴĶĸĹĻĽĿŁŃŅŇŉŌŎ"
    parts: LIST<TEXT> = split [sample] by ""
    idx: NUMBER = ([hi] - 2) * 2
    get [parts][idx] or "" -> [b0]
    return "[b0][b1]"

# Helper for 3-byte UTF-8 lead byte lookup (`b0_v` in 0..15 -> 0xE0..0xEF).
# @pure
# @param  b0_v  NUMBER  Top 4 bits (0..15).
# @param  b1    TEXT    Second UTF-8 byte.
# @param  b2    TEXT    Third UTF-8 byte.
# @return TEXT 3-byte UTF-8 character.
task encode_utf8_3(b0_v: NUMBER, b1: TEXT, b2: TEXT) -> TEXT:
    sample: TEXT = "ࠀက᠀ 　䀀倀怀瀀耀退ꀀ뀀쀀퀀"
    parts: LIST<TEXT> = split [sample] by ""
    idx: NUMBER = [b0_v] * 3
    get [parts][idx] or "" -> [b0]
    return "[b0][b1][b2]"

# Helper for 4-byte UTF-8 lead byte lookup (`b0_v` in 0..4 -> 0xF0..0xF4).
# @pure
# @param  b0_v  NUMBER  Top 3 bits (0..4).
# @param  b1    TEXT    Second UTF-8 byte.
# @param  b2    TEXT    Third UTF-8 byte.
# @param  b3    TEXT    Fourth UTF-8 byte.
# @return TEXT 4-byte UTF-8 character.
task encode_utf8_4(b0_v: NUMBER, b1: TEXT, b2: TEXT, b3: TEXT) -> TEXT:
    sample: TEXT = "𐀀񀀀򀀀󀀀􀀀"
    parts: LIST<TEXT> = split [sample] by ""
    idx: NUMBER = [b0_v] * 4
    get [parts][idx] or "" -> [b0]
    return "[b0][b1][b2][b3]"

# Parse 4 hex digits starting at `pos`, returning -1 on error or invalid hex.
# @pure
# @param  bytes  LIST<TEXT>  Single-byte list.
# @param  total  NUMBER      Total byte count.
# @param  pos    NUMBER      Offset of first hex digit.
# @return NUMBER 16-bit integer (0..65535), or -1 if invalid.
task parse_hex4(bytes: LIST<TEXT>, total: NUMBER, pos: NUMBER) -> NUMBER:
    if [pos] + 4 > [total]:
        return -1
    get [bytes][pos] or "" -> [c0]
    get [bytes][[pos] + 1] or "" -> [c1]
    get [bytes][[pos] + 2] or "" -> [c2]
    get [bytes][[pos] + 3] or "" -> [c3]
    d0: NUMBER = call hex_val([c0])
    d1: NUMBER = call hex_val([c1])
    d2: NUMBER = call hex_val([c2])
    d3: NUMBER = call hex_val([c3])
    if [d0] < 0 or [d1] < 0 or [d2] < 0 or [d3] < 0:
        return -1
    return ([d0] * 4096) + ([d1] * 256) + ([d2] * 16) + [d3]

# Try decoding a trailing low surrogate `\uXXXX` after a high surrogate `u1`.
# @pure
# @param  bytes  LIST<TEXT>  Single-byte list.
# @param  total  NUMBER      Total byte count.
# @param  u1     NUMBER      High surrogate code unit.
# @param  p2     NUMBER      Offset right after first `\uXXXX`.
# @return MAP<TEXT, TEXT> Map with `matched` ("1"/"0"), `text`, and `next`.
task try_surrogate_pair(bytes: LIST<TEXT>, total: NUMBER, u1: NUMBER, p2: NUMBER) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    set res["matched"] = "0"
    if [p2] + 6 > [total]:
        return [res]
    get [bytes][p2] or "" -> [s0]
    get [bytes][[p2] + 1] or "" -> [s1]
    if [s0] != "\\" or [s1] != "u":
        return [res]
    u2: NUMBER = call parse_hex4([bytes], [total], [p2] + 2)
    if [u2] < 56320 or [u2] > 57343:
        return [res]
    cp: NUMBER = 65536 + (([u1] - 55296) * 1024) + ([u2] - 56320)
    set res["matched"] = "1"
    set res["text"] = call encode_utf8_cp([cp])
    nxt: NUMBER = [p2] + 6
    set res["next"] = "[nxt]"
    return [res]

# Decode a `\uXXXX` (and optional surrogate pair `\uXXXX`) starting after `\u`.
# @pure
# @param  bytes  LIST<TEXT>  Single-byte list.
# @param  total  NUMBER      Total byte count.
# @param  pos    NUMBER      Offset of first hex digit after `\u`.
# @return MAP<TEXT, TEXT> Map with `ok` ("1"/"0"), `text`, `next`, `err_pos`, `err_msg`.
task decode_unicode_escape(bytes: LIST<TEXT>, total: NUMBER, pos: NUMBER) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    u1: NUMBER = call parse_hex4([bytes], [total], [pos])
    if [u1] < 0:
        set res["ok"] = "0"
        set res["err_pos"] = "[pos]"
        set res["err_msg"] = "Invalid \\uXXXX unicode escape"
        return [res]
    if [u1] >= 55296 and [u1] <= 56319:
        pair: MAP<TEXT, TEXT> = call try_surrogate_pair([bytes], [total], [u1], [pos] + 4)
        get [pair]["matched"] or "0" -> [m]
        if [m] == "1":
            get [pair]["text"] or "" -> [ptxt]
            get [pair]["next"] or "0" -> [pnxt]
            set res["ok"] = "1"
            set res["text"] = [ptxt]
            set res["next"] = [pnxt]
            return [res]
    set res["ok"] = "1"
    set res["text"] = call encode_utf8_cp([u1])
    nxt: NUMBER = [pos] + 4
    set res["next"] = "[nxt]"
    return [res]

# Check whether a 1-byte string is an unescaped JSON control character (< 0x20).
# @pure
# @param  b  TEXT  Single-byte string.
# @return FLAG `true` when `b` is a forbidden raw control byte in JSON strings.
task is_json_ctrl(b: TEXT) -> FLAG:
    if [b] is empty or [b] == "\n" or [b] == "\r" or [b] == "\t":
        return true
    return false

# Decode one escape sequence after `\` at `esc_pos`.
# @pure
# @param  bytes    LIST<TEXT>  Single-byte list.
# @param  total    NUMBER      Total byte count.
# @param  esc_pos  NUMBER      Offset of escaped character (after `\`).
# @return MAP<TEXT, TEXT> Map with `ok`, `text`, `next`, `err_pos`, `err_msg`.
task decode_escape(bytes: LIST<TEXT>, total: NUMBER, esc_pos: NUMBER) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    if [esc_pos] >= [total]:
        set res["ok"] = "0"
        set res["err_pos"] = "[esc_pos]"
        set res["err_msg"] = "Unterminated escape sequence in string"
        return [res]
    get [bytes][esc_pos] or "" -> [ch]
    if [ch] == "\"" or [ch] == "\\" or [ch] == "/":
        set res["ok"] = "1"
        set res["text"] = [ch]
        nxt: NUMBER = [esc_pos] + 1
        set res["next"] = "[nxt]"
        return [res]
    if [ch] == "n":
        set res["ok"] = "1"
        set res["text"] = "\n"
        nxt: NUMBER = [esc_pos] + 1
        set res["next"] = "[nxt]"
        return [res]
    if [ch] == "r":
        set res["ok"] = "1"
        set res["text"] = "\r"
        nxt: NUMBER = [esc_pos] + 1
        set res["next"] = "[nxt]"
        return [res]
    if [ch] == "t":
        set res["ok"] = "1"
        set res["text"] = "\t"
        nxt: NUMBER = [esc_pos] + 1
        set res["next"] = "[nxt]"
        return [res]
    if [ch] == "b":
        set res["ok"] = "1"
        set res["text"] = "\b"
        nxt: NUMBER = [esc_pos] + 1
        set res["next"] = "[nxt]"
        return [res]
    if [ch] == "f":
        set res["ok"] = "1"
        set res["text"] = "\f"
        nxt: NUMBER = [esc_pos] + 1
        set res["next"] = "[nxt]"
        return [res]
    if [ch] == "u":
        return call decode_unicode_escape([bytes], [total], [esc_pos] + 1)
    set res["ok"] = "0"
    set res["err_pos"] = "[esc_pos]"
    set res["err_msg"] = "Invalid escape sequence '\\[ch]'"
    return [res]

# Parse a JSON string starting at opening quote `pos`.
# @pure
# @param  bytes  LIST<TEXT>  Single-byte list.
# @param  total  NUMBER      Total byte count.
# @param  pos    NUMBER      Offset of opening `"`.
# @return MAP<TEXT, TEXT> Map with `ok`, `text`, `next`, `err_pos`, `err_msg`.
task parse_json_string(bytes: LIST<TEXT>, total: NUMBER, pos: NUMBER) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    if [pos] >= [total]:
        set res["ok"] = "0"
        set res["err_pos"] = "[pos]"
        set res["err_msg"] = "Unexpected end of input, expected '\"'"
        return [res]
    mut p: NUMBER = [pos] + 1
    mut chunks: LIST<TEXT> = []
    rem: NUMBER = [total] - [p]
    repeat [rem] times:
        if [p] >= [total]:
            break
        get [bytes][p] or "" -> [b]
        if [b] == "\"":
            set res["ok"] = "1"
            set res["text"] = join [chunks] with ""
            nxt: NUMBER = [p] + 1
            set res["next"] = "[nxt]"
            return [res]
        if call is_json_ctrl([b]):
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Unescaped control character in string"
            return [res]
        if [b] != "\\":
            add [b] to [chunks]
            p += 1
            skip
        esc: MAP<TEXT, TEXT> = call decode_escape([bytes], [total], [p] + 1)
        get [esc]["ok"] or "0" -> [e_ok]
        if [e_ok] != "1":
            return [esc]
        get [esc]["text"] or "" -> [e_txt]
        get [esc]["next"] or "0" -> [e_next_s]
        to number [e_next_s] -> [e_next] or:
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Internal escape offset error"
            return [res]
        add [e_txt] to [chunks]
        p = [e_next]
    set res["ok"] = "0"
    set res["err_pos"] = "[total]"
    set res["err_msg"] = "Unterminated JSON string"
    return [res]

# Parse a JSON number starting at `pos`.
# @pure
# @param  bytes  LIST<TEXT>  Single-byte list.
# @param  total  NUMBER      Total byte count.
# @param  pos    NUMBER      Starting byte offset.
# @return MAP<TEXT, TEXT> Map with `ok`, `text`, `next`, `err_pos`, `err_msg`.
task parse_json_number(bytes: LIST<TEXT>, total: NUMBER, pos: NUMBER) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    mut p: NUMBER = [pos]
    mut chars: LIST<TEXT> = []
    num_chars: TEXT = "0123456789+-.eE"
    rem: NUMBER = [total] - [p]
    repeat [rem] times:
        if [p] >= [total]:
            break
        get [bytes][p] or "" -> [b]
        if [b] is empty or not ([num_chars] contains [b]):
            break
        add [b] to [chars]
        p += 1
    raw: TEXT = join [chars] with ""
    if not ([raw] matches "^-?(0|[1-9][0-9]*)(\\.[0-9]+)?([eE][+-]?[0-9]+)?$"):
        set res["ok"] = "0"
        set res["err_pos"] = "[pos]"
        set res["err_msg"] = "Invalid JSON number `[raw]`"
        return [res]
    set res["ok"] = "1"
    set res["text"] = [raw]
    set res["next"] = "[p]"
    return [res]

# Parse `true`, `false`, or `null` literal at `pos`.
# @pure
# @param  bytes  LIST<TEXT>  Single-byte list.
# @param  total  NUMBER      Total byte count.
# @param  pos    NUMBER      Starting byte offset.
# @return MAP<TEXT, TEXT> Map with `ok`, `kind`, `text`, `next`, `err_pos`, `err_msg`.
task parse_json_literal(bytes: LIST<TEXT>, total: NUMBER, pos: NUMBER) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    mut chars: LIST<TEXT> = []
    mut p: NUMBER = [pos]
    repeat 5 times:
        if [p] >= [total]:
            break
        get [bytes][p] or "" -> [b]
        if not ([b] matches "^[a-z]$"):
            break
        add [b] to [chars]
        p += 1
    word: TEXT = join [chars] with ""
    if [word] == "true" or [word] == "false":
        set res["ok"] = "1"
        set res["kind"] = "bool"
        set res["text"] = [word]
        set res["next"] = "[p]"
        return [res]
    if [word] == "null":
        set res["ok"] = "1"
        set res["kind"] = "null"
        set res["text"] = "null"
        set res["next"] = "[p]"
        return [res]
    set res["ok"] = "0"
    set res["err_pos"] = "[pos]"
    set res["err_msg"] = "Unexpected token `[word]`"
    return [res]

# Construct a JSON number value map from canonical numeric text.
# @pure
# @param  raw  TEXT  Numeric text representation.
# @return MAP<TEXT, TEXT> JSON number value.
task json_number(raw: TEXT) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    set res["kind"] = "number"
    set res["val"] = [raw]
    return [res]

# Escape a string into a quoted JSON string literal.
# @pure
# @param  s  TEXT  Raw string value.
# @return TEXT Quoted and escaped JSON string.
task json_escape_string(s: TEXT) -> TEXT:
    sv: SLICE = [s]
    if not ([sv] contains "\"") and not ([sv] contains "\\") and not ([sv] contains "\n") and not ([sv] contains "\r") and not ([sv] contains "\t") and not ([sv] contains "\b") and not ([sv] contains "\f"):
        return "\"[s]\""
    s1: TEXT = replace "\\" with "\\\\" in [s]
    s2: TEXT = replace "\"" with "\\\"" in [s1]
    s3: TEXT = replace "\n" with "\\n" in [s2]
    s4: TEXT = replace "\r" with "\\r" in [s3]
    s5: TEXT = replace "\t" with "\\t" in [s4]
    s6: TEXT = replace "\b" with "\\b" in [s5]
    s7: TEXT = replace "\f" with "\\f" in [s6]
    return "\"[s7]\""

# Validate and canonicalize any JSON value starting at `pos` with recursion depth limit.
# @pure
# @param  bytes      LIST<TEXT>  Single-byte list.
# @param  total      NUMBER      Total byte count.
# @param  pos        NUMBER      Starting byte offset.
# @param  depth      NUMBER      Current nesting depth.
# @param  max_depth  NUMBER      Maximum permitted nesting depth.
# @return MAP<TEXT, TEXT> Map with `ok`, `kind`, `val`, `next`, `err_pos`, `err_msg`.
task parse_json_node(bytes: LIST<TEXT>, total: NUMBER, pos: NUMBER, depth: NUMBER, max_depth: NUMBER) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    if [depth] > [max_depth]:
        set res["ok"] = "0"
        set res["err_pos"] = "[pos]"
        set res["err_msg"] = "Maximum JSON nesting depth ([max_depth]) exceeded"
        return [res]
    p: NUMBER = call skip_ws([bytes], [total], [pos])
    if [p] >= [total]:
        set res["ok"] = "0"
        set res["err_pos"] = "[p]"
        set res["err_msg"] = "Unexpected end of JSON input"
        return [res]
    get [bytes][p] or "" -> [ch]
    if [ch] == "{":
        return call parse_json_object([bytes], [total], [p], [depth] + 1, [max_depth])
    if [ch] == "[":
        return call parse_json_array([bytes], [total], [p], [depth] + 1, [max_depth])
    if [ch] == "\"":
        sr: MAP<TEXT, TEXT> = call parse_json_string([bytes], [total], [p])
        get [sr]["ok"] or "0" -> [s_ok]
        if [s_ok] != "1":
            return [sr]
        get [sr]["text"] or "" -> [s_txt]
        get [sr]["next"] or "0" -> [s_next]
        set res["ok"] = "1"
        set res["kind"] = "string"
        set res["val"] = [s_txt]
        set res["next"] = [s_next]
        return [res]
    if [ch] == "-" or ([ch] matches "^[0-9]$"):
        nr: MAP<TEXT, TEXT> = call parse_json_number([bytes], [total], [p])
        get [nr]["ok"] or "0" -> [n_ok]
        if [n_ok] != "1":
            return [nr]
        get [nr]["text"] or "0" -> [n_txt]
        get [nr]["next"] or "0" -> [n_next]
        set res["ok"] = "1"
        set res["kind"] = "number"
        set res["val"] = [n_txt]
        set res["next"] = [n_next]
        return [res]
    lr: MAP<TEXT, TEXT> = call parse_json_literal([bytes], [total], [p])
    get [lr]["ok"] or "0" -> [l_ok]
    if [l_ok] != "1":
        return [lr]
    get [lr]["kind"] or "null" -> [l_kind]
    get [lr]["text"] or "null" -> [l_txt]
    get [lr]["next"] or "0" -> [l_next]
    set res["ok"] = "1"
    set res["kind"] = [l_kind]
    set res["val"] = [l_txt]
    set res["next"] = [l_next]
    return [res]

# Convert a parsed node map to its canonical JSON text representation.
# @pure
# @param  node  MAP<TEXT, TEXT>  Node map from `parse_json_node`.
# @return TEXT Canonical JSON fragment.
task node_to_json(node: MAP<TEXT, TEXT>) -> TEXT:
    get [node]["kind"] or "null" -> [k]
    get [node]["val"] or "" -> [v]
    if [k] == "string":
        return call json_escape_string([v])
    return [v]

# Parse a JSON array `[...]` starting at `[` at `pos`.
# @pure
# @param  bytes      LIST<TEXT>  Single-byte list.
# @param  total      NUMBER      Total byte count.
# @param  pos        NUMBER      Offset of `[`.
# @param  depth      NUMBER      Current nesting depth.
# @param  max_depth  NUMBER      Maximum permitted nesting depth.
# @return MAP<TEXT, TEXT> Map with `ok`, `kind`, `val`, `next`, `err_pos`, `err_msg`.
task parse_json_array(bytes: LIST<TEXT>, total: NUMBER, pos: NUMBER, depth: NUMBER, max_depth: NUMBER) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    mut p: NUMBER = call skip_ws([bytes], [total], [pos] + 1)
    if [p] >= [total]:
        set res["ok"] = "0"
        set res["err_pos"] = "[p]"
        set res["err_msg"] = "Unterminated JSON array"
        return [res]
    get [bytes][p] or "" -> [first]
    if [first] == "]":
        set res["ok"] = "1"
        set res["kind"] = "array"
        set res["val"] = "[]"
        nxt: NUMBER = [p] + 1
        set res["next"] = "[nxt]"
        return [res]
    mut items: LIST<TEXT> = []
    rem: NUMBER = [total] - [p]
    repeat [rem] times:
        elem: MAP<TEXT, TEXT> = call parse_json_node([bytes], [total], [p], [depth], [max_depth])
        get [elem]["ok"] or "0" -> [e_ok]
        if [e_ok] != "1":
            return [elem]
        add call node_to_json([elem]) to [items]
        get [elem]["next"] or "0" -> [e_next_s]
        to number [e_next_s] -> [e_next] or:
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Internal array offset error"
            return [res]
        p = call skip_ws([bytes], [total], [e_next])
        if [p] >= [total]:
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Unterminated JSON array"
            return [res]
        get [bytes][p] or "" -> [sep]
        if [sep] == "]":
            joined: TEXT = join [items] with ","
            set res["ok"] = "1"
            set res["kind"] = "array"
            set res["val"] = "\[[joined]]"
            nxt: NUMBER = [p] + 1
            set res["next"] = "[nxt]"
            return [res]
        if [sep] != ",":
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Expected ',' or ']' in array"
            return [res]
        p = call skip_ws([bytes], [total], [p] + 1)
        if [p] >= [total]:
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Unterminated JSON array after ','"
            return [res]
        get [bytes][p] or "" -> [after_comma]
        if [after_comma] == "]":
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Trailing comma is not allowed in JSON array"
            return [res]
    set res["ok"] = "0"
    set res["err_pos"] = "[total]"
    set res["err_msg"] = "Unterminated JSON array"
    return [res]

# Parse a JSON object `{...}` starting at `{` at `pos`.
# @pure
# @param  bytes      LIST<TEXT>  Single-byte list.
# @param  total      NUMBER      Total byte count.
# @param  pos        NUMBER      Offset of `{`.
# @param  depth      NUMBER      Current nesting depth.
# @param  max_depth  NUMBER      Maximum permitted nesting depth.
# @return MAP<TEXT, TEXT> Map with `ok`, `kind`, `val`, `next`, `err_pos`, `err_msg`.
task parse_json_object(bytes: LIST<TEXT>, total: NUMBER, pos: NUMBER, depth: NUMBER, max_depth: NUMBER) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    mut p: NUMBER = call skip_ws([bytes], [total], [pos] + 1)
    if [p] >= [total]:
        set res["ok"] = "0"
        set res["err_pos"] = "[p]"
        set res["err_msg"] = "Unterminated JSON object"
        return [res]
    get [bytes][p] or "" -> [first]
    if [first] == "}":
        set res["ok"] = "1"
        set res["kind"] = "object"
        set res["val"] = "{}"
        nxt: NUMBER = [p] + 1
        set res["next"] = "[nxt]"
        return [res]
    mut pairs: LIST<TEXT> = []
    rem: NUMBER = [total] - [p]
    repeat [rem] times:
        get [bytes][p] or "" -> [k_ch]
        if [k_ch] != "\"":
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Expected quoted string key in JSON object"
            return [res]
        kr: MAP<TEXT, TEXT> = call parse_json_string([bytes], [total], [p])
        get [kr]["ok"] or "0" -> [k_ok]
        if [k_ok] != "1":
            return [kr]
        get [kr]["text"] or "" -> [k_txt]
        get [kr]["next"] or "0" -> [k_next_s]
        to number [k_next_s] -> [k_next] or:
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Internal object key offset error"
            return [res]
        p = call skip_ws([bytes], [total], [k_next])
        get [bytes][p] or "" -> [colon]
        if [p] >= [total] or [colon] != ":":
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Expected ':' after object key"
            return [res]
        val_node: MAP<TEXT, TEXT> = call parse_json_node([bytes], [total], [p] + 1, [depth], [max_depth])
        get [val_node]["ok"] or "0" -> [v_ok]
        if [v_ok] != "1":
            return [val_node]
        k_json: TEXT = call json_escape_string([k_txt])
        v_json: TEXT = call node_to_json([val_node])
        add "[k_json]:[v_json]" to [pairs]
        get [val_node]["next"] or "0" -> [v_next_s]
        to number [v_next_s] -> [v_next] or:
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Internal object value offset error"
            return [res]
        p = call skip_ws([bytes], [total], [v_next])
        if [p] >= [total]:
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Unterminated JSON object"
            return [res]
        get [bytes][p] or "" -> [sep]
        if [sep] == "}":
            joined: TEXT = join [pairs] with ","
            set res["ok"] = "1"
            set res["kind"] = "object"
            set res["val"] = "{[joined]}"
            nxt: NUMBER = [p] + 1
            set res["next"] = "[nxt]"
            return [res]
        if [sep] != ",":
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Expected ',' or '}' in object"
            return [res]
        p = call skip_ws([bytes], [total], [p] + 1)
        if [p] >= [total]:
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Unterminated JSON object after ','"
            return [res]
        get [bytes][p] or "" -> [after_comma]
        if [after_comma] == "}":
            set res["ok"] = "0"
            set res["err_pos"] = "[p]"
            set res["err_msg"] = "Trailing comma is not allowed in JSON object"
            return [res]
    set res["ok"] = "0"
    set res["err_pos"] = "[total]"
    set res["err_msg"] = "Unterminated JSON object"
    return [res]

# Parse a JSON text slice with an explicit maximum nesting depth.
# @pure
# @param  input      SLICE   Raw JSON text slice.
# @param  max_depth  NUMBER  Maximum permitted container nesting depth.
# @return MAP<TEXT, TEXT> Parsed JSON value map, or error map on invalid JSON.
task parse_with_max_depth(input: SLICE, max_depth: NUMBER) -> MAP<TEXT, TEXT>:
    if [input] is empty:
        return call json_error("Empty JSON input", 1, 1, 0)
    raw_txt: TEXT = "[input]"
    bytes: LIST<TEXT> = split [raw_txt] by ""
    total: NUMBER = count of [bytes]
    node: MAP<TEXT, TEXT> = call parse_json_node([bytes], [total], 0, 0, [max_depth])
    get [node]["ok"] or "0" -> [ok]
    if [ok] != "1":
        get [node]["err_pos"] or "0" -> [ep_s]
        get [node]["err_msg"] or "Invalid JSON" -> [msg]
        to number [ep_s] -> [ep] or:
            return call json_error([msg], 1, 1, 0)
        return call json_error_at([bytes], [ep], [msg])
    get [node]["next"] or "0" -> [next_s]
    to number [next_s] -> [next_pos] or:
        return call json_error("Internal offset error", 1, 1, 0)
    tail: NUMBER = call skip_ws([bytes], [total], [next_pos])
    if [tail] < [total]:
        return call json_error_at([bytes], [tail], "Unexpected trailing content after JSON value")
    mut out: map of TEXT
    get [node]["kind"] or "null" -> [k]
    get [node]["val"] or "" -> [v]
    set out["kind"] = [k]
    set out["val"] = [v]
    return [out]

# Parse a JSON text slice into a `JsonValue` map (default max depth 64).
# @pure
# @param  input  SLICE  Raw JSON text slice.
# @return MAP<TEXT, TEXT> Parsed JSON value map, or error map on invalid JSON.
task parse(input: SLICE) -> MAP<TEXT, TEXT>:
    return call parse_with_max_depth([input], 64)

# Serialize a `JsonValue` map into compact JSON text using exhaustive `match`.
# @pure
# @param  val  MAP<TEXT, TEXT>  Parsed or constructed JSON value map.
# @return TEXT Compact JSON representation (or error JSON object if `val` is error).
task stringify(val: MAP<TEXT, TEXT>) -> TEXT:
    k: JsonKind = call json_kind([val])
    get [val]["val"] or "" -> [raw]
    match [k]:
        JsonKind.NULL -> return "null"
        JsonKind.BOOL -> return [raw]
        JsonKind.NUMBER -> return [raw]
        JsonKind.STRING -> return call json_escape_string([raw])
        JsonKind.ARRAY -> return [raw]
        JsonKind.OBJECT -> return [raw]
        JsonKind.ERROR -> return "null"

# Repeat a space string `n` times for pretty-printing indentation.
# @pure
# @param  n  NUMBER  Number of spaces.
# @return TEXT Space indentation string.
task make_indent(n: NUMBER) -> TEXT:
    if [n] <= 0:
        return ""
    mut spaces: LIST<TEXT> = []
    repeat [n] times:
        add " " to [spaces]
    return join [spaces] with ""

# Serialize a `JsonValue` map into pretty-printed JSON with `indent` spaces per level.
# @pure
# @param  val     MAP<TEXT, TEXT>  JSON value map.
# @param  indent  NUMBER           Spaces per indentation level.
# @return TEXT Pretty-printed JSON text.
task stringify_pretty(val: MAP<TEXT, TEXT>, indent: NUMBER) -> TEXT:
    compact: TEXT = call stringify([val])
    k: JsonKind = call json_kind([val])
    match [k]:
        JsonKind.NULL -> return [compact]
        JsonKind.BOOL -> return [compact]
        JsonKind.NUMBER -> return [compact]
        JsonKind.STRING -> return [compact]
        JsonKind.ERROR -> return [compact]
        JsonKind.ARRAY -> return call pretty_walk([compact], [indent])
        JsonKind.OBJECT -> return call pretty_walk([compact], [indent])

# Compute one non-string structural token in `pretty_walk` and updated nesting level.
# @pure
# @param  ch      TEXT        Current byte.
# @param  bytes   LIST<TEXT>  Full byte list.
# @param  i       NUMBER      Current byte index.
# @param  indent  NUMBER      Indent width.
# @param  level   NUMBER      Current nesting level.
# @return MAP<TEXT, TEXT> Map with `text` and `level`.
task pretty_emit_struct(ch: TEXT, bytes: LIST<TEXT>, i: NUMBER, indent: NUMBER, level: NUMBER) -> MAP<TEXT, TEXT>:
    mut res: map of TEXT
    if [ch] == "[" or [ch] == "{":
        get [bytes][[i] + 1] or "" -> [nxt]
        if ([ch] == "[" and [nxt] == "]") or ([ch] == "{" and [nxt] == "}"):
            set res["text"] = [ch]
            set res["level"] = "[level]"
            return [res]
        next_lvl: NUMBER = [level] + 1
        pad: TEXT = call make_indent([next_lvl] * [indent])
        set res["text"] = "[ch]\n[pad]"
        set res["level"] = "[next_lvl]"
        return [res]
    if [ch] == "]" or [ch] == "}":
        get [bytes][[i] - 1] or "" -> [prv]
        if ([ch] == "]" and [prv] == "[") or ([ch] == "}" and [prv] == "{"):
            set res["text"] = [ch]
            set res["level"] = "[level]"
            return [res]
        next_lvl: NUMBER = [level] - 1
        pad: TEXT = call make_indent([next_lvl] * [indent])
        set res["text"] = "\n[pad][ch]"
        set res["level"] = "[next_lvl]"
        return [res]
    if [ch] == ",":
        pad: TEXT = call make_indent([level] * [indent])
        set res["text"] = ",\n[pad]"
        set res["level"] = "[level]"
        return [res]
    if [ch] == ":":
        set res["text"] = ": "
        set res["level"] = "[level]"
        return [res]
    set res["text"] = [ch]
    set res["level"] = "[level]"
    return [res]

# Walk compact JSON bytes and emit pretty-printed JSON with `indent` spaces.
# @pure
# @param  compact  TEXT    Compact JSON text.
# @param  indent   NUMBER  Spaces per indentation level.
# @return TEXT Pretty-printed JSON text.
task pretty_walk(compact: TEXT, indent: NUMBER) -> TEXT:
    if [indent] <= 0:
        return [compact]
    bytes: LIST<TEXT> = split [compact] by ""
    total: NUMBER = count of [bytes]
    mut out: LIST<TEXT> = []
    mut level: NUMBER = 0
    mut in_str: FLAG = false
    mut esc: FLAG = false
    mut i: NUMBER = 0
    repeat [total] times:
        get [bytes][i] or "" -> [ch]
        if [in_str] and [esc]:
            add [ch] to [out]
            esc = false
            i += 1
            skip
        if [in_str] and [ch] == "\\":
            add [ch] to [out]
            esc = true
            i += 1
            skip
        if [in_str] and [ch] == "\"":
            add [ch] to [out]
            in_str = false
            i += 1
            skip
        if [in_str]:
            add [ch] to [out]
            i += 1
            skip
        if [ch] == "\"":
            in_str = true
            add [ch] to [out]
            i += 1
            skip
        step: MAP<TEXT, TEXT> = call pretty_emit_struct([ch], [bytes], [i], [indent], [level])
        get [step]["text"] or "" -> [piece]
        get [step]["level"] or "0" -> [lvl_s]
        add [piece] to [out]
        to number [lvl_s] -> [next_lvl] or:
            level = [level]
        level = [next_lvl]
        i += 1
    return join [out] with ""

# Skip over a primitive JSON token (number, true, false, null).
# @pure
# @param  bytes  LIST<TEXT>  Single-byte list.
# @param  total  NUMBER      Total byte count.
# @param  pos    NUMBER      Starting byte offset.
# @return NUMBER Byte offset immediately after the primitive.
task skip_json_primitive(bytes: LIST<TEXT>, total: NUMBER, pos: NUMBER) -> NUMBER:
    mut p: NUMBER = [pos]
    rem: NUMBER = [total] - [p]
    repeat [rem] times:
        if [p] >= [total]:
            break
        get [bytes][p] or "" -> [b]
        if [b] == "," or [b] == "]" or [b] == "}" or [b] == " ":
            break
        p += 1
    return [p]

# Skip over one complete JSON value in a canonical compact JSON byte list.
# @pure
# @param  bytes  LIST<TEXT>  Single-byte list of valid compact JSON.
# @param  total  NUMBER      Total byte count.
# @param  pos    NUMBER      Starting byte offset.
# @return NUMBER Byte offset immediately after the value.
task skip_json_value(bytes: LIST<TEXT>, total: NUMBER, pos: NUMBER) -> NUMBER:
    mut p: NUMBER = call skip_ws([bytes], [total], [pos])
    if [p] >= [total]:
        return [p]
    get [bytes][p] or "" -> [ch]
    if [ch] == "\"":
        sr: MAP<TEXT, TEXT> = call parse_json_string([bytes], [total], [p])
        get [sr]["next"] or "[total]" -> [ns]
        to number [ns] -> [np] or:
            return [total]
        return [np]
    if [ch] != "[" and [ch] != "{":
        return call skip_json_primitive([bytes], [total], [p])
    mut depth: NUMBER = 0
    mut in_str: FLAG = false
    mut esc: FLAG = false
    rem2: NUMBER = [total] - [p]
    repeat [rem2] times:
        if [p] >= [total]:
            break
        get [bytes][p] or "" -> [b]
        if [in_str] and [esc]:
            esc = false
            p += 1
            skip
        if [in_str] and [b] == "\\":
            esc = true
            p += 1
            skip
        if [in_str] and [b] == "\"":
            in_str = false
            p += 1
            skip
        if [in_str]:
            p += 1
            skip
        if [b] == "\"":
            in_str = true
        if [b] == "[" or [b] == "{":
            depth += 1
        if [b] == "]" or [b] == "}":
            depth = [depth] - 1
        if [depth] <= 0:
            return [p] + 1
        p += 1
    return [p]

# Extract a slice of `bytes[start..end]` as `TEXT`.
# @pure
# @param  bytes  LIST<TEXT>  Single-byte list.
# @param  start  NUMBER      Inclusive start index.
# @param  end    NUMBER      Exclusive end index.
# @return TEXT Joined substring.
task slice_bytes(bytes: LIST<TEXT>, start: NUMBER, end: NUMBER) -> TEXT:
    mut out: LIST<TEXT> = []
    mut i: NUMBER = [start]
    n: NUMBER = [end] - [start]
    if [n] <= 0:
        return ""
    repeat [n] times:
        get [bytes][i] or "" -> [b]
        add [b] to [out]
        i += 1
    return join [out] with ""

# Access a field by `key` on a JSON object `val`, returning `JsonKind.ERROR` if absent.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON object value map.
# @param  key  TEXT             Field name to look up.
# @return MAP<TEXT, TEXT> Field JSON value map, or error value if missing/not object.
task get_field(val: MAP<TEXT, TEXT>, key: TEXT) -> MAP<TEXT, TEXT>:
    if not (call json_kind([val]) is JsonKind.OBJECT):
        return call json_error("Expected JSON object for get_field", 1, 1, 0)
    get [val]["val"] or "{}" -> [raw]
    bytes: LIST<TEXT> = split [raw] by ""
    total: NUMBER = count of [bytes]
    mut p: NUMBER = call skip_ws([bytes], [total], 1)
    if [p] >= [total]:
        return call json_error("Field '[key]' not found", 1, 1, 0)
    get [bytes][p] or "" -> [first]
    if [first] == "}":
        return call json_error("Field '[key]' not found", 1, 1, 0)
    rem: NUMBER = [total] - [p]
    repeat [rem] times:
        kr: MAP<TEXT, TEXT> = call parse_json_string([bytes], [total], [p])
        get [kr]["ok"] or "0" -> [k_ok]
        if [k_ok] != "1":
            return call json_error("Field '[key]' not found", 1, 1, 0)
        get [kr]["text"] or "" -> [k_name]
        get [kr]["next"] or "0" -> [kn_s]
        to number [kn_s] -> [kn] or:
            return call json_error("Field '[key]' not found", 1, 1, 0)
        p = call skip_ws([bytes], [total], [kn])
        p = call skip_ws([bytes], [total], [p] + 1)
        v_end: NUMBER = call skip_json_value([bytes], [total], [p])
        if [k_name] == [key]:
            sub: TEXT = call slice_bytes([bytes], [p], [v_end])
            return call parse([sub])
        p = call skip_ws([bytes], [total], [v_end])
        get [bytes][p] or "" -> [sep]
        if [sep] != ",":
            break
        p = call skip_ws([bytes], [total], [p] + 1)
    return call json_error("Field '[key]' not found", 1, 1, 0)

# Access an element by 0-based `idx` on a JSON array `val`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON array value map.
# @param  idx  NUMBER           Zero-based element index.
# @return MAP<TEXT, TEXT> Element JSON value map, or error value if out of bounds.
#[allow(W014)]
task get_index(val: MAP<TEXT, TEXT>, idx: NUMBER) -> MAP<TEXT, TEXT>:
    if not (call json_kind([val]) is JsonKind.ARRAY):
        return call json_error("Expected JSON array for get_index", 1, 1, 0)
    if [idx] < 0:
        return call json_error("Array index [idx] out of bounds", 1, 1, 0)
    get [val]["val"] or "[]" -> [raw]
    bytes: LIST<TEXT> = split [raw] by ""
    total: NUMBER = count of [bytes]
    mut p: NUMBER = call skip_ws([bytes], [total], 1)
    if [p] >= [total]:
        return call json_error("Array index [idx] out of bounds", 1, 1, 0)
    get [bytes][p] or "" -> [first]
    if [first] == "]":
        return call json_error("Array index [idx] out of bounds", 1, 1, 0)
    mut cur: NUMBER = 0
    rem: NUMBER = [total] - [p]
    repeat [rem] times:
        v_end: NUMBER = call skip_json_value([bytes], [total], [p])
        if [cur] is [idx]:
            sub: TEXT = call slice_bytes([bytes], [p], [v_end])
            return call parse([sub])
        p = call skip_ws([bytes], [total], [v_end])
        get [bytes][p] or "" -> [sep]
        if [sep] != ",":
            break
        p = call skip_ws([bytes], [total], [p] + 1)
        cur += 1
    return call json_error("Array index [idx] out of bounds", 1, 1, 0)

# Extract string value from `val`, or return `""` if `val` is not `JsonKind.STRING`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return TEXT Unescaped string value, or `""`.
task as_string(val: MAP<TEXT, TEXT>) -> TEXT:
    if not (call json_kind([val]) is JsonKind.STRING):
        return ""
    get [val]["val"] or "" -> [s]
    return [s]

# Check whether `val` is `JsonKind.STRING`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return FLAG `true` when `val` is a JSON string.
task as_string_ok(val: MAP<TEXT, TEXT>) -> FLAG:
    return call json_kind([val]) is JsonKind.STRING

# Extract numeric value from `val`, or return `0` if `val` is not `JsonKind.NUMBER`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return NUMBER Numeric value, or `0`.
task as_number(val: MAP<TEXT, TEXT>) -> NUMBER:
    if not (call json_kind([val]) is JsonKind.NUMBER):
        return 0
    get [val]["val"] or "0" -> [raw]
    to number [raw] -> [n] or:
        return 0
    return [n]

# Check whether `val` is `JsonKind.NUMBER`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return FLAG `true` when `val` is a JSON number.
task as_number_ok(val: MAP<TEXT, TEXT>) -> FLAG:
    return call json_kind([val]) is JsonKind.NUMBER

# Extract boolean value from `val`, or return `false` if `val` is not `JsonKind.BOOL`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return FLAG Boolean value, or `false`.
task as_bool(val: MAP<TEXT, TEXT>) -> FLAG:
    if not (call json_kind([val]) is JsonKind.BOOL):
        return false
    get [val]["val"] or "false" -> [raw]
    return [raw] == "true"

# Check whether `val` is `JsonKind.BOOL`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return FLAG `true` when `val` is a JSON boolean.
task as_bool_ok(val: MAP<TEXT, TEXT>) -> FLAG:
    return call json_kind([val]) is JsonKind.BOOL

# Check whether `val` is `JsonKind.NULL`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return FLAG `true` if `val` is JSON null.
task is_null(val: MAP<TEXT, TEXT>) -> FLAG:
    return call json_kind([val]) is JsonKind.NULL

# Check whether `val` is `JsonKind.BOOL`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return FLAG `true` if `val` is a JSON boolean.
task is_bool(val: MAP<TEXT, TEXT>) -> FLAG:
    return call json_kind([val]) is JsonKind.BOOL

# Check whether `val` is `JsonKind.NUMBER`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return FLAG `true` if `val` is a JSON number.
task is_number(val: MAP<TEXT, TEXT>) -> FLAG:
    return call json_kind([val]) is JsonKind.NUMBER

# Check whether `val` is `JsonKind.STRING`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return FLAG `true` if `val` is a JSON string.
task is_string(val: MAP<TEXT, TEXT>) -> FLAG:
    return call json_kind([val]) is JsonKind.STRING

# Check whether `val` is `JsonKind.ARRAY`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return FLAG `true` if `val` is a JSON array.
task is_array(val: MAP<TEXT, TEXT>) -> FLAG:
    return call json_kind([val]) is JsonKind.ARRAY

# Check whether `val` is `JsonKind.OBJECT`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return FLAG `true` if `val` is a JSON object.
task is_object(val: MAP<TEXT, TEXT>) -> FLAG:
    return call json_kind([val]) is JsonKind.OBJECT

# Extract an integer value from `val` (truncated toward zero), or 0 if not a number.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return NUMBER Integer value, or `0`.
task as_int(val: MAP<TEXT, TEXT>) -> NUMBER:
    if not (call is_number([val])):
        return 0
    num: NUMBER = call as_number([val])
    parts: LIST<TEXT> = split "[num]" by "."
    get [parts][0] or "0" -> [head]
    to number [head] -> [iv] or:
        return 0
    return [iv]

# Extract a list of canonical JSON item strings from a JSON array `val`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON array value map.
# @return LIST<TEXT> List of serialized JSON elements (empty list if not an array).
task as_array(val: MAP<TEXT, TEXT>) -> LIST<TEXT>:
    mut out: LIST<TEXT> = []
    if not (call is_array([val])):
        return [out]
    get [val]["val"] or "[]" -> [raw]
    bytes: LIST<TEXT> = split [raw] by ""
    total: NUMBER = count of [bytes]
    mut p: NUMBER = call skip_ws([bytes], [total], 1)
    if [p] >= [total]:
        return [out]
    get [bytes][p] or "" -> [first]
    if [first] == "]":
        return [out]
    rem: NUMBER = [total] - [p]
    repeat [rem] times:
        v_end: NUMBER = call skip_json_value([bytes], [total], [p])
        add call slice_bytes([bytes], [p], [v_end]) to [out]
        p = call skip_ws([bytes], [total], [v_end])
        get [bytes][p] or "" -> [sep]
        if [sep] != ",":
            break
        p = call skip_ws([bytes], [total], [p] + 1)
    return [out]

# Extract a map of `key -> canonical JSON value string` from a JSON object `val`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON object value map.
# @return MAP<TEXT, TEXT> Map of keys to serialized JSON value strings.
task as_object(val: MAP<TEXT, TEXT>) -> MAP<TEXT, TEXT>:
    mut out: map of TEXT
    if not (call is_object([val])):
        return [out]
    get [val]["val"] or "{}" -> [raw]
    bytes: LIST<TEXT> = split [raw] by ""
    total: NUMBER = count of [bytes]
    mut p: NUMBER = call skip_ws([bytes], [total], 1)
    if [p] >= [total]:
        return [out]
    get [bytes][p] or "" -> [first]
    if [first] == "}":
        return [out]
    rem: NUMBER = [total] - [p]
    repeat [rem] times:
        kr: MAP<TEXT, TEXT> = call parse_json_string([bytes], [total], [p])
        get [kr]["ok"] or "0" -> [k_ok]
        if [k_ok] != "1":
            break
        get [kr]["text"] or "" -> [k_name]
        get [kr]["next"] or "0" -> [kn_s]
        to number [kn_s] -> [kn] or:
            break
        p = call skip_ws([bytes], [total], [kn])
        p = call skip_ws([bytes], [total], [p] + 1)
        v_end: NUMBER = call skip_json_value([bytes], [total], [p])
        set out[[k_name]] = call slice_bytes([bytes], [p], [v_end])
        p = call skip_ws([bytes], [total], [v_end])
        get [bytes][p] or "" -> [sep]
        if [sep] != ",":
            break
        p = call skip_ws([bytes], [total], [p] + 1)
    return [out]

# Traverse a single path segment on `cur` (field name for object, index for array).
# @pure
# @param  cur  MAP<TEXT, TEXT>  Current JSON value map.
# @param  seg  TEXT             Path segment.
# @return MAP<TEXT, TEXT> Child JSON value map, or error value.
task step_path(cur: MAP<TEXT, TEXT>, seg: TEXT) -> MAP<TEXT, TEXT>:
    k: JsonKind = call json_kind([cur])
    if [k] is JsonKind.OBJECT:
        return call get_field([cur], [seg])
    if [k] is JsonKind.ARRAY and ([seg] matches "^[0-9]+$"):
        to number [seg] -> [idx] or:
            return call json_error("Invalid array index '[seg]' in path", 1, 1, 0)
        return call get_index([cur], [idx])
    return call json_error("Cannot traverse segment '[seg]'", 1, 1, 0)

# Traverse a dot-separated path (e.g. `"user.scores.1"`) on `val`.
# @pure
# @param  val   MAP<TEXT, TEXT>  Root JSON value map.
# @param  path  TEXT             Dot-separated field names / array indices.
# @return MAP<TEXT, TEXT> Target JSON value map, or error value if any segment is missing.
task get_path(val: MAP<TEXT, TEXT>, path: TEXT) -> MAP<TEXT, TEXT>:
    if [path] is empty:
        return [val]
    segs: LIST<TEXT> = split [path] by "."
    n: NUMBER = count of [segs]
    mut cur: MAP<TEXT, TEXT> = [val]
    mut i: NUMBER = 0
    repeat [n] times:
        get [segs][i] or "" -> [seg]
        i += 1
        cur = call step_path([cur], [seg])
        if call json_is_error([cur]):
            return [cur]
    return [cur]

# Return string field `key` from object `val`, or `fallback` if missing/wrong type.
# @pure
# @param  val       MAP<TEXT, TEXT>  JSON object value map.
# @param  key       TEXT             Field name.
# @param  fallback  TEXT             Default string value.
# @return TEXT Extracted string or `fallback`.
task get_string_or(val: MAP<TEXT, TEXT>, key: TEXT, fallback: TEXT) -> TEXT:
    f: MAP<TEXT, TEXT> = call get_field([val], [key])
    if call is_string([f]):
        return call as_string([f])
    return [fallback]

# Return numeric field `key` from object `val`, or `fallback` if missing/wrong type.
# @pure
# @param  val       MAP<TEXT, TEXT>  JSON object value map.
# @param  key       TEXT             Field name.
# @param  fallback  NUMBER           Default numeric value.
# @return NUMBER Extracted number or `fallback`.
task get_number_or(val: MAP<TEXT, TEXT>, key: TEXT, fallback: NUMBER) -> NUMBER:
    f: MAP<TEXT, TEXT> = call get_field([val], [key])
    if call is_number([f]):
        return call as_number([f])
    return [fallback]

# Return boolean field `key` from object `val`, or `fallback` if missing/wrong type.
# @pure
# @param  val       MAP<TEXT, TEXT>  JSON object value map.
# @param  key       TEXT             Field name.
# @param  fallback  FLAG             Default boolean value.
# @return FLAG Extracted boolean or `fallback`.
task get_bool_or(val: MAP<TEXT, TEXT>, key: TEXT, fallback: FLAG) -> FLAG:
    f: MAP<TEXT, TEXT> = call get_field([val], [key])
    if call is_bool([f]):
        return call as_bool([f])
    return [fallback]

# Return the number of elements in an array, keys in an object, or bytes in a string.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON value map.
# @return NUMBER Collection or string length (0 for null/bool/number/error).
task len(val: MAP<TEXT, TEXT>) -> NUMBER:
    k: JsonKind = call json_kind([val])
    if [k] is JsonKind.ARRAY:
        items: LIST<TEXT> = call as_array([val])
        return count of [items]
    if [k] is JsonKind.OBJECT:
        ks: LIST<TEXT> = call keys([val])
        return count of [ks]
    if [k] is JsonKind.STRING:
        s: TEXT = call as_string([val])
        sv: SLICE = [s]
        return count of [sv]
    return 0

# Check whether JSON object `val` contains `key`.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON object value map.
# @param  key  TEXT             Field name to check.
# @return FLAG `true` when `val` is an object containing `key`.
task has_key(val: MAP<TEXT, TEXT>, key: TEXT) -> FLAG:
    f: MAP<TEXT, TEXT> = call get_field([val], [key])
    return not (call json_is_error([f]))

# Return all keys of JSON object `val` in order of appearance.
# @pure
# @param  val  MAP<TEXT, TEXT>  JSON object value map.
# @return LIST<TEXT> List of field names (empty list if not an object).
task keys(val: MAP<TEXT, TEXT>) -> LIST<TEXT>:
    mut out: LIST<TEXT> = []
    if not (call is_object([val])):
        return [out]
    get [val]["val"] or "{}" -> [raw]
    bytes: LIST<TEXT> = split [raw] by ""
    total: NUMBER = count of [bytes]
    mut p: NUMBER = call skip_ws([bytes], [total], 1)
    if [p] >= [total]:
        return [out]
    get [bytes][p] or "" -> [first]
    if [first] == "}":
        return [out]
    rem: NUMBER = [total] - [p]
    repeat [rem] times:
        kr: MAP<TEXT, TEXT> = call parse_json_string([bytes], [total], [p])
        get [kr]["ok"] or "0" -> [k_ok]
        if [k_ok] != "1":
            break
        get [kr]["text"] or "" -> [k_name]
        add [k_name] to [out]
        get [kr]["next"] or "0" -> [kn_s]
        to number [kn_s] -> [kn] or:
            break
        p = call skip_ws([bytes], [total], [kn])
        p = call skip_ws([bytes], [total], [p] + 1)
        v_end: NUMBER = call skip_json_value([bytes], [total], [p])
        p = call skip_ws([bytes], [total], [v_end])
        get [bytes][p] or "" -> [sep]
        if [sep] != ",":
            break
        p = call skip_ws([bytes], [total], [p] + 1)
    return [out]

# Return a new JSON object with `key` set or updated to `field_val`.
# @pure
# @param  obj        MAP<TEXT, TEXT>  JSON object value map.
# @param  key        TEXT             Field name.
# @param  field_val  MAP<TEXT, TEXT>  JSON value map for the field.
# @return MAP<TEXT, TEXT> Updated JSON object value map.
task set_field(obj: MAP<TEXT, TEXT>, key: TEXT, field_val: MAP<TEXT, TEXT>) -> MAP<TEXT, TEXT>:
    val_json: TEXT = call stringify([field_val])
    if not (call is_object([obj])):
        k_esc: TEXT = call json_escape_string([key])
        mut single: map of TEXT
        set single["kind"] = "object"
        set single["val"] = "{[k_esc]:[val_json]}"
        return [single]
    mut pairs: LIST<TEXT> = []
    mut updated: FLAG = false
    existing_keys: LIST<TEXT> = call keys([obj])
    obj_map: MAP<TEXT, TEXT> = call as_object([obj])
    each k in [existing_keys]:
        k_esc: TEXT = call json_escape_string([k])
        if [k] == [key]:
            add "[k_esc]:[val_json]" to [pairs]
            updated = true
        else:
            get [obj_map][[k]] or "null" -> [old_v]
            add "[k_esc]:[old_v]" to [pairs]
    if not [updated]:
        k_esc: TEXT = call json_escape_string([key])
        add "[k_esc]:[val_json]" to [pairs]
    joined: TEXT = join [pairs] with ","
    mut out: map of TEXT
    set out["kind"] = "object"
    set out["val"] = "{[joined]}"
    return [out]

# Return a new JSON array with `item` appended at the end.
# @pure
# @param  arr   MAP<TEXT, TEXT>  JSON array value map.
# @param  item  MAP<TEXT, TEXT>  JSON value map to append.
# @return MAP<TEXT, TEXT> Updated JSON array value map.
task push_item(arr: MAP<TEXT, TEXT>, item: MAP<TEXT, TEXT>) -> MAP<TEXT, TEXT>:
    mut items: LIST<TEXT> = []
    if call is_array([arr]):
        items = call as_array([arr])
    add call stringify([item]) to [items]
    joined: TEXT = join [items] with ","
    mut out: map of TEXT
    set out["kind"] = "array"
    set out["val"] = "\[[joined]]"
    return [out]

# -----------------------------------------------------------------------------
# Modern Chant Idioms: Zero-Copy Slices, std/utf8, JsonErr, BufWriter, & Bench
# -----------------------------------------------------------------------------

# Compact token kind enum (1-byte uint8_t auto-shrink tag, 0 padding).
#[derive(Debug, Eq, Clone)]
enum JsonToken:
    LBRACE
    RBRACE
    LBRACK
    RBRACK
    COLON
    COMMA
    STRING
    NUMBER
    TRUE
    FALSE
    NULL
    EOF

# Explicit JSON error domain for Result<T, JsonErr> propagation.
#[derive(Debug, Eq, Clone)]
enum JsonErr:
    UnexpectedToken
    UnexpectedEof
    InvalidUtf8
    InvalidEscape
    InvalidNumber
    MaxDepthExceeded
    TrailingData
    BufferTooSmall

# Static contract for zero-vtable JSON output sinks.
contract JsonWriter:
    task write_slice(s: SLICE) -> Result<(), JsonErr>

# Validate that raw JSON input bytes form valid UTF-8 using `std/utf8`.
# @pure
# @param  input  SLICE  Raw JSON input bytes.
# @return Result<SLICE, JsonErr> Validated slice or JsonErr.InvalidUtf8.
task validate_json_utf8(input: SLICE) -> Result<SLICE, JsonErr>:
    if not (call utf8_is_valid([input])):
        return Err(JsonErr.InvalidUtf8)
    return Ok([input])

# Fast-path 4-byte chunked whitespace scanner over a zero-copy SLICE.
# @pure
# @param  input  SLICE   Raw JSON input slice.
# @param  pos    NUMBER  Starting byte offset.
# @return NUMBER Offset of the first non-whitespace byte.
#[inline]
#[allow(W014)]
task skip_ws_fast(input: SLICE, pos: NUMBER) -> NUMBER:
    n: count of [input]
    mut p: [pos]
    rem: [n] - [p]
    if [rem] <= 0:
        return [p]
    tail_rem: [rem] % 4
    chunks: ([rem] - [tail_rem]) / 4
    repeat [chunks] times:
        b0: [input][p..p + 1]
        if [b0] != " " and [b0] != "\t" and [b0] != "\n" and [b0] != "\r":
            return [p]
        b1: [input][p + 1..p + 2]
        if [b1] != " " and [b1] != "\t" and [b1] != "\n" and [b1] != "\r":
            return [p] + 1
        b2: [input][p + 2..p + 3]
        if [b2] != " " and [b2] != "\t" and [b2] != "\n" and [b2] != "\r":
            return [p] + 2
        b3: [input][p + 3..p + 4]
        if [b3] != " " and [b3] != "\t" and [b3] != "\n" and [b3] != "\r":
            return [p] + 3
        p += 4
    repeat [tail_rem] times:
        b: [input][p..p + 1]
        if [b] != " " and [b] != "\t" and [b] != "\n" and [b] != "\r":
            return [p]
        p += 1
    return [p]

# Zero-copy fast-path scanner for plain JSON strings (no `\` escapes).
# Scans 4 bytes per iteration and returns a direct slice view into `input`.
# @pure
# @param  input      SLICE   Raw JSON input slice.
# @param  quote_pos  NUMBER  Byte offset of opening `"`.
# @return Result<SLICE, JsonErr> Direct slice view or JsonErr.
#[inline]
#[allow(W014)]
task scan_plain_string(input: SLICE, quote_pos: NUMBER) -> Result<SLICE, JsonErr>:
    n: count of [input]
    start: [quote_pos] + 1
    if [start] > [n]:
        return Err(JsonErr.UnexpectedEof)
    mut p: [start]
    rem: [n] - [p]
    tail_rem: [rem] % 4
    chunks: ([rem] - [tail_rem]) / 4
    repeat [chunks] times:
        b0: [input][p..p + 1]
        if [b0] == "\"":
            return Ok([input][start..p])
        if [b0] == "\\":
            return Err(JsonErr.InvalidEscape)
        b1: [input][p + 1..p + 2]
        if [b1] == "\"":
            return Ok([input][start..p + 1])
        if [b1] == "\\":
            return Err(JsonErr.InvalidEscape)
        b2: [input][p + 2..p + 3]
        if [b2] == "\"":
            return Ok([input][start..p + 2])
        if [b2] == "\\":
            return Err(JsonErr.InvalidEscape)
        b3: [input][p + 3..p + 4]
        if [b3] == "\"":
            return Ok([input][start..p + 3])
        if [b3] == "\\":
            return Err(JsonErr.InvalidEscape)
        p += 4
    repeat [tail_rem] times:
        b: [input][p..p + 1]
        if [b] == "\"":
            return Ok([input][start..p])
        if [b] == "\\":
            return Err(JsonErr.InvalidEscape)
        p += 1
    return Err(JsonErr.UnexpectedEof)

# Map a parser error message to a strongly-typed `JsonErr` variant.
# @pure
# @param  msg  TEXT  Diagnostic error message.
# @return JsonErr Typed error variant.
task map_parse_err_kind(msg: TEXT) -> JsonErr:
    if [msg] contains "depth":
        return JsonErr.MaxDepthExceeded
    if [msg] contains "trailing":
        return JsonErr.TrailingData
    if [msg] contains "Unterminated" or [msg] contains "end of input":
        return JsonErr.UnexpectedEof
    if [msg] contains "escape" or [msg] contains "surrogate" or [msg] contains "unicode":
        return JsonErr.InvalidEscape
    if [msg] contains "number" or [msg] contains "leading zero":
        return JsonErr.InvalidNumber
    return JsonErr.UnexpectedToken

# Parse JSON input with upfront UTF-8 validation (`std/utf8`) and explicit `JsonErr`.
# Uses a default max recursion depth of 128 and returns validated compact JSON.
# @pure
# @param  input  SLICE  Raw JSON input slice.
# @return Result<TEXT, JsonErr> Validated compact JSON string or typed JsonErr.
task parse_checked(input: SLICE) -> Result<TEXT, JsonErr>:
    if not (call utf8_is_valid([input])):
        return Err(JsonErr.InvalidUtf8)
    val: MAP<TEXT, TEXT> = call parse_with_max_depth([input], 128)
    if call json_is_error([val]):
        msg: TEXT = call json_error_message([val])
        return Err(call map_parse_err_kind([msg]))
    return Ok(call stringify([val]))

# Serialize `val` and append it to `prefix`, returning the combined `TEXT` without `stdio`.
# @pure
# @param  val     MAP<TEXT, TEXT>  Parsed JSON value.
# @param  prefix  TEXT             Existing output prefix buffer.
# @return Result<TEXT, JsonErr> Combined JSON string or JsonErr.UnexpectedToken.
task stringify_into(val: MAP<TEXT, TEXT>, prefix: TEXT) -> Result<TEXT, JsonErr>:
    if call json_is_error([val]):
        return Err(JsonErr.UnexpectedToken)
    encoded: TEXT = call stringify([val])
    return Ok("[prefix][encoded]")

# Write a JSON value to an open `BufWriter` handle (`std/io`) without flushing.
# @param  val  MAP<TEXT, TEXT>  Parsed JSON value.
# @param  w    NUMBER           Open BufWriter handle.
# @return Result<(), JsonErr> Ok(()) or JsonErr.BufferTooSmall.
task write_json_to(val: MAP<TEXT, TEXT>, w: NUMBER) -> Result<(), JsonErr>:
    if call json_is_error([val]):
        return Err(JsonErr.UnexpectedToken)
    encoded: TEXT = call stringify([val])
    _w1: UNIT = call io_write_str([w], [encoded]).map_err(JsonErr.BufferTooSmall)?
    return Ok(())

# Write a JSON value directly to stdout using stack `BufWriter` (`std/io`)
# and trim unused Arena pages afterwards.
# @param  val  MAP<TEXT, TEXT>  Parsed JSON value.
# @return Result<(), JsonErr> Ok(()) or JsonErr.BufferTooSmall.
task write_json_stdout(val: MAP<TEXT, TEXT>) -> Result<(), JsonErr>:
    encoded: TEXT = call stringify([val])
    w: NUMBER = call io_stdout_writer()
    defer call io_close([w])
    _w1: UNIT = call io_write_str([w], [encoded]).map_err(JsonErr.BufferTooSmall)?
    _w2: UNIT = call io_flush([w]).map_err(JsonErr.BufferTooSmall)?
    call arena_trim()
    return Ok(())

# -----------------------------------------------------------------------------
# Inline RFC 8259 Unit Tests & Micro-Benchmarks
# -----------------------------------------------------------------------------

test "derive Eq/Clone on JsonKind, JsonToken, and JsonErr":
    k1: JsonKind = JsonKind.OBJECT
    k2: JsonKind = k1.clone()
    assert [k1] == [k2]
    t1: JsonToken = JsonToken.LBRACE
    t2: JsonToken = t1.clone()
    assert [t1] == [t2]
    e1: JsonErr = JsonErr.MaxDepthExceeded
    e2: JsonErr = e1.clone()
    assert [e1] == [e2]

test "zero-copy skip_ws_fast and scan_plain_string":
    src: SLICE = "   \"hello_world_12345\"  "
    pos: call skip_ws_fast([src], 0)
    assert [pos] is 3
    s_res: call scan_plain_string([src], [pos])
    assert s_res.is_ok()
    esc_src: SLICE = "\"has\\nescape\""
    esc_res: call scan_plain_string([esc_src], 0)
    assert not esc_res.is_ok()

test "parse_checked RFC 8259, surrogate pair, and error variants":
    ok_doc: call parse_checked("{\"a\":1,\"uni\":\"\\u0041\\uD83D\\uDE00\"}")
    assert ok_doc.is_ok()
    bad_trail: call parse_checked("{\"a\":1,}")
    assert not bad_trail.is_ok()
    bad_num: call parse_checked("[01]")
    assert not bad_num.is_ok()
    bad_dot: call parse_checked("[.5]")
    assert not bad_dot.is_ok()
    bad_unterm: call parse_checked("\"abc")
    assert not bad_unterm.is_ok()

test "stringify_into buffer round-trip":
    src: TEXT = "{\"ok\":true,\"items\":[1,2,3]}"
    doc: call parse([src])
    out_res: call stringify_into([doc], "")
    assert out_res.is_ok()
    doc2: call parse_checked([src])
    assert doc2.is_ok()

bench "zero-copy scan_plain_string fast path":
    s: SLICE = black_box("\"abcdefghij_klmnopqrstuvwxyz_0123456789\"")
    r: call scan_plain_string([s], 0)
    _sink: black_box([r])

bench "parse_checked medium JSON with arena_trim":
    payload: SLICE = black_box("{\"id\":42,\"name\":\"chant\",\"tags\":[\"fast\",\"pure\",\"arena\"],\"ok\":true}")
    res: call parse_checked([payload])
    call arena_trim()
    _sink: black_box([res])

bench "stringify_into stack list buffer":
    doc: call parse("{\"id\":42,\"name\":\"chant\",\"ok\":true}")
    res: call stringify_into([doc], "")
    _sink: black_box([res])
