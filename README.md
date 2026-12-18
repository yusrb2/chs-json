# chs-json

Zero-bloat, pure RFC 8259 JSON parser, serializer, and query library for `chant-lang` with `line:col` error diagnostics, exhaustive `match` serialization, and recursion depth limits.

## Module Layout

| File | Description |
| :--- | :--- |
| `lib/json.chs` | Pure JSON parser (`parse`, `parse_with_max_depth`), serializers (`stringify`, `stringify_pretty`), type checks, path lookup, and collection mutators. |
| `tests/json_test.chs` | Unit tests for escapes, `\uXXXX` + surrogate pairs, `line:col` errors, depth limits, `get_path`, mutations, and round-trips. |

## API Summary

- **Model & Status:** `enum JsonKind` (`NULL`, `BOOL`, `NUMBER`, `STRING`, `ARRAY`, `OBJECT`, `ERROR`), `json_kind`, `json_is_error`, `is_null`, `is_bool`, `is_number`, `is_string`, `is_array`, `is_object`
- **Constructors:** `json_null`, `json_bool`, `json_number`, `json_from_number` (serializes `NaN`/`Inf` to `null`), `json_string`, `json_error`
- **Parsing & Errors:** `parse`, `parse_with_max_depth`, `json_error_message`, `json_error_line`, `json_error_col`, `json_error_offset`
- **Serialization:** `stringify`, `stringify_pretty`
- **Query, Extraction & Mutation:** `get_field`, `get_index`, `get_path`, `as_string`, `as_number`, `as_int`, `as_bool`, `as_array`, `as_object`, `get_string_or`, `get_number_or`, `get_bool_or`, `len`, `has_key`, `keys`, `set_field`, `push_item`
