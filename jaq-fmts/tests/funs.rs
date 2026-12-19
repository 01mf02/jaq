pub mod common;

use serde_json::json;

// 41 = 0x29
yields!(fromcbor1, "[41] | tobytes | fromcbor", -10);
yields!(fromcbor2, "[99, 230, 176, 180] | tobytes | fromcbor", "水");
yields!(tocbor, "-10 | tocbor | . == ([41] | tobytes)", true);

// "---" starts a new value, "..." ends a previous value
yields!(fromyaml_doc1, r#""---\n1" | fromyaml"#, 1);
yields!(fromyaml_doc2, r#""1\n..." | fromyaml"#, 1);
yields!(fromyaml_doc3, r#""---\n1\n..." | fromyaml"#, 1);
yields!(fromyaml_nan, r#"".nan" | fromyaml | isnan"#, true);
yields!(fromyaml_inf, r#"".inf" | fromyaml == infinite"#, true);
yields!(fromyaml_ninf, r#""-.inf" | fromyaml == -infinite"#, true);
yields!(fromyaml_bytes, r#""!!binary SGkh" | fromyaml"#, "Hi!");
yields!(fromyaml_str, r#""abc" | fromyaml"#, "abc");
yields!(
    fromyaml_arr,
    r#""[0.0, abc]" | fromyaml"#,
    json!([0.0, "abc"])
);
yields!(
    fromyaml_obj,
    r#""{\"a\":1,true: 2,3: 4}" | fromyaml | keys"#,
    json!([true, 3, "a"])
);
yields!(fromyaml_none, r#""" | [fromyaml]"#, json!([]));
yields!(fromyaml_many, r#""1\n---\n2" | [fromyaml]"#, [1, 2]);

yields!(toyaml_nan, "nan | toyaml", ".nan");
yields!(toyaml_inf, "[infinite,-infinite] | toyaml", "[.inf, -.inf]");
yields!(toyaml_bytes, r#""Hi!" | tobytes | toyaml"#, "!!binary SGkh");
yields!(toyaml_str, r#""abc" | toyaml"#, r#"abc"#);
yields!(
    toyaml_doc_markers,
    r#"["--- x", "... x", "---\tx", "...\tx"] | map(toyaml | fromyaml)"#,
    ["--- x", "... x", "---\tx", "...\tx"]
);
yields!(toyaml_arr, r#"[0.0, "abc"] | toyaml"#, r#"[0.0, abc]"#);
yields!(
    toyaml_trailing_dash,
    r#"["a -", {b: "b\t-"}, "c -"] | . == (toyaml | fromyaml)"#,
    true
);
yields!(
    toyaml_obj,
    "{a: 1, (true): 2, (3): 4} | toyaml",
    "{a: 1, true: 2, 3: 4}"
);
yields!(
    toyaml_ff,
    r"255 | tobytes | tostring | toyaml | explode",
    [-255]
);

#[test]
fn yaml_roundtrip_keys() {
    let obj = json!({"a ": 1, "a": 2, "a\t": 3});
    common::give(obj.clone(), "toyaml | fromyaml", obj);
}

#[test]
fn yaml_roundtrip_strings() {
    let strings = json!(["+1", ".5", "+.5", "-.5e2", "+.Inf", "-.INF", ".NaN", "amy ", "amy\t"]);
    common::give(strings.clone(), "toyaml | fromyaml", strings);
}

yields!(
    fromlogfmt,
    r#""ignore prefix a=1  im_wrong   b=\"hello, world!\" \"ignore this\"   c=3.14  d=\"x=x\"" | fromlogfmt"#,
    json!({"a": 1, "b": "hello, world!", "c": 3.14, "d": "x=x"})
);
