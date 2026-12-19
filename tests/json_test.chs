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
    n_val: NUMBER = call as_number([v_num])
    assert ([n_val] - (-12.5)) < 0.000001 and ((-12.5) - [n_val]) < 0.000001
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

test "type checks, get_path, defaults, and collection mutation":
    src: TEXT = "{\"a\":{\"b\":[10,{\"c\":\"ok\"}],\"flag\":true,\"flt\":42.9}}"
    doc: MAP<TEXT, TEXT> = call parse([src])
    assert call is_object([doc])
    assert not call is_array([doc])
    assert call is_null(call json_null())
    assert call is_bool(call json_bool(false))
    assert call is_number(call json_from_number(7))
    assert call is_string(call json_string("hi"))
    assert call is_number(call json_from_number(0))
    assert call is_number(call json_from_number(-42.5))
    assert call get_path([doc], "a.b.1.c").as_string() == "ok"
    assert call get_path([doc], "a.b.0").as_int() is 10
    assert call get_path([doc], "a.flt").as_int() is 42
    assert call json_is_error(call get_path([doc], "a.missing.x"))
    sub_a: MAP<TEXT, TEXT> = call get_field([doc], "a")
    assert call get_bool_or([sub_a], "flag", false)
    assert not call get_bool_or([sub_a], "absent", false)
    flt_val: NUMBER = call get_number_or([sub_a], "flt", 0)
    assert ([flt_val] - 42.9) < 0.000001 and (42.9 - [flt_val]) < 0.000001
    assert call get_number_or([sub_a], "absent", 99) is 99
    assert call get_string_or([sub_a], "absent", "fallback") == "fallback"
    assert call has_key([sub_a], "b")
    assert not call has_key([sub_a], "z")
    ks: LIST<TEXT> = call keys([sub_a])
    assert count of [ks] is 3
    assert call len([sub_a]) is 3
    arr_items: LIST<TEXT> = call as_array(call get_field([sub_a], "b"))
    assert count of [arr_items] is 2
    obj_map: MAP<TEXT, TEXT> = call as_object([sub_a])
    get [obj_map]["flag"] or "" -> [flag_raw]
    assert [flag_raw] == "true"
    mut built: MAP<TEXT, TEXT> = call parse("{}")
    built = call set_field([built], "x", call json_from_number(1))
    built = call set_field([built], "x", call json_from_number(2))
    assert call get_number_or([built], "x", 0) is 2
    mut arr: MAP<TEXT, TEXT> = call parse("[]")
    arr = call push_item([arr], call json_string("one"))
    arr = call push_item([arr], call json_string("two"))
    assert call len([arr]) is 2
    assert call get_index([arr], 1).as_string() == "two"
    d_ok: MAP<TEXT, TEXT> = call parse_with_max_depth("[[1]]", 2)
    assert not call json_is_error([d_ok])
    d_err: MAP<TEXT, TEXT> = call parse_with_max_depth("[[[1]]]", 2)
    assert call json_is_error([d_err])
