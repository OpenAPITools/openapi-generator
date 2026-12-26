use rust_axum_integer_types_test::models::*;

#[test]
fn test_integer_enums_are_json_numbers() {
    for (json, level) in [("-1", Level::Low), ("0", Level::Normal), ("1", Level::High)] {
        assert_eq!(serde_json::from_str::<Level>(json).unwrap(), level);
        assert_eq!(serde_json::to_string(&level).unwrap(), json);
    }

    let big: BigEnum = serde_json::from_str("9007199254740993").unwrap();
    assert_eq!(big, BigEnum::Variant9007199254740993);
    assert_eq!(serde_json::to_string(&big).unwrap(), "9007199254740993");
}

#[test]
fn test_other_values_are_rejected() {
    for json in ["2", "300", "-2", "0.5", r#""1""#, "null"] {
        assert!(serde_json::from_str::<Level>(json).is_err(), "{json}");
    }
}

#[test]
fn test_integer_enum_in_a_model() {
    let json = r#"{"legacy_uint32":1,"legacy_uint64":2,"positive_int32":3,"positive_int64":4,"small_positive":5,"level":-1,"big_enum":1}"#;
    let types: IntegerTypes = serde_json::from_str(json).unwrap();
    assert_eq!(types.level, Some(Level::Low));
    assert_eq!(serde_json::to_string(&types).unwrap(), json);
}

#[cfg(feature = "server")]
#[test]
fn test_integer_enum_outside_of_json() {
    // Query parameters and headers hold the number as text
    let query: GetIntegersQueryParams = serde_html_form::from_str(
        "legacy_uint32=1&legacy_uint64=2&positive_int32=3&positive_int64=4&small_positive=5&level=-1",
    )
    .unwrap();
    assert_eq!(query.level, Some(Level::Low));
    assert_eq!("-1".parse::<Level>().unwrap(), Level::Low);
    assert_eq!(Level::Low.to_string(), "-1");
}
