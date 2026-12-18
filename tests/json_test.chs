import "../lib/json.chs"

test "parse primitives and safe accessors":
    v_null: MAP<TEXT, TEXT> = call parse("null")
    assert call json_kind([v_null]) is JsonKind.NULL
    v_true: MAP<TEXT, TEXT> = call parse("  true ")
    assert call json_kind([v_true]) is JsonKind.BOOL
    assert call as_bool([v_true])
    assert call as_bool_ok([v_true])
    v_num: MAP<TEXT, TEXT> = call parse("-12.5")
    assert call json_kind([v_num]) is JsonKind.NUMBER
    assert call as_number([v_num]) is -12.5
    v_str: MAP<TEXT, TEXT> = call parse("\"hello\"")
    assert call json_kind([v_str]) is JsonKind.STRING
    assert call as_string([v_str]) == "hello"

test "nested object, array, and UFCS chaining":
    src: TEXT = "{\"user\":{\"name\":\"Budi\",\"active\":true},\"scores\":[10,20,30]}"
    doc: MAP<TEXT, TEXT> = call parse([src])
    assert not call json_is_error([doc])
    name: TEXT = doc.get_field("user").get_field("name").as_string()
    active: FLAG = doc.get_field("user").get_field("active").as_bool()
    second: NUMBER = doc.get_field("scores").get_index(1).as_number()
    assert [name] == "Budi"
    assert [active]
    assert [second] is 20
    missing: MAP<TEXT, TEXT> = doc.get_field("nope")
    assert call json_is_error([missing])

test "string escapes and unicode escapes":
    src: TEXT = "{\"msg\":\"line1\\n\\t\\\"ok\\\"\\\\\",\"uni\":\"\\u0041\\u00e9\\uD83D\\uDE80\"}"
    doc: MAP<TEXT, TEXT> = call parse([src])
    assert not call json_is_error([doc])
    msg: TEXT = doc.get_field("msg").as_string()
    uni: TEXT = doc.get_field("uni").as_string()
    assert [msg] == "line1\n\t\"ok\"\\"
    assert [uni] == "Aé🚀"

test "malformed json line:col error diagnostics":
    e1: MAP<TEXT, TEXT> = call parse("{\n  \"a\": 1,\n}")
    assert call json_is_error([e1])
    assert call json_error_line([e1]) is 3
    assert call json_error_col([e1]) is 1
    e2: MAP<TEXT, TEXT> = call parse("{unquoted: 1}")
    assert call json_is_error([e2])
    assert call json_error_line([e2]) is 1
    assert call json_error_col([e2]) is 2
    e3: MAP<TEXT, TEXT> = call parse("[01]")
    assert call json_is_error([e3])
    e4: MAP<TEXT, TEXT> = call parse("[1, 2")
    assert call json_is_error([e4])
    e5: MAP<TEXT, TEXT> = call parse("123 extra")
    assert call json_is_error([e5])

test "recursion depth limit":
    mut deep: LIST<TEXT> = []
    repeat 70 times:
        add "[" to [deep]
    add "1" to [deep]
    repeat 70 times:
        add "]" to [deep]
    payload: TEXT = join [deep] with ""
    err: MAP<TEXT, TEXT> = call parse([payload])
    assert call json_is_error([err])

test "stringify, pretty-print, and round-trip":
    src: TEXT = "{\"a\":1,\"b\":[true,\"x\\ny\",null]}"
    doc1: MAP<TEXT, TEXT> = call parse([src])
    compact: TEXT = call stringify([doc1])
    pretty: TEXT = call stringify_pretty([doc1], 2)
    assert [pretty] contains "\n"
    doc2: MAP<TEXT, TEXT> = call parse([pretty])
    assert not call json_is_error([doc2])
    assert call stringify([doc2]) == [compact]
