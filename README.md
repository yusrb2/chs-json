# chs-json

Zero-bloat, pure JSON parser and serializer for `chant-lang` with `line:col` error diagnostics, exhaustive `match` serialization, and recursion depth limits.

## Module Layout

| File | Description |
| :--- | :--- |
| `lib/json.chs` | Pure JSON parser (`parse`), serializers (`stringify`, `stringify_pretty`), and safe accessors. |
| `tests/json_test.chs` | Unit tests for nested structures, escapes, `\uXXXX`, `line:col` errors, depth limit, and round-trips. |

## API Summary

- **Model & Status:** `enum JsonKind` (`NULL`, `BOOL`, `NUMBER`, `STRING`, `ARRAY`, `OBJECT`, `ERROR`), `json_kind`, `json_is_error`
- **Parsing & Errors:** `parse`, `json_error_message`, `json_error_line`, `json_error_col`, `json_error_offset`
- **Serialization:** `stringify`, `stringify_pretty`
- **Safe Accessors:** `get_field`, `get_index`, `as_string`, `as_number`, `as_bool`, `as_string_ok`, `as_number_ok`, `as_bool_ok`

## Verification

```sh
chant check --strict lib/json.chs tests/json_test.chs
chant check --audit lib/json.chs tests/json_test.chs
chant test --sanitize tests/json_test.chs
```
