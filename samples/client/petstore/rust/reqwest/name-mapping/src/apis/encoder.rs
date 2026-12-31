//! Encoding of request parameters.
//!
//! Internal use only.

use percent_encoding::{utf8_percent_encode, NON_ALPHANUMERIC};
use serde_json::Value;

/// Encode everything except unreserved characters.
/// RFC3986 refers (src: https://www.rfc-editor.org/info/rfc3986/#section-2.3).
const ENCODING_SET: &percent_encoding::AsciiSet = &NON_ALPHANUMERIC
    .remove(b'-').remove(b'.').remove(b'_').remove(b'~');

pub fn urlencode<T: AsRef<str>>(s: T) -> String {
    utf8_percent_encode(s.as_ref(), ENCODING_SET).to_string()
}

fn pair_encode(name: &str, value: &str) -> String {
    format!("{}={}", urlencode(name), urlencode(value))
}

fn value_to_string(value: &Value) -> String {
    match value {
        Value::String(value) => value.clone(), // Renders as string
        value => value.to_string(), // Renders as JSON string
    }
}

/// Internal use only
/// Encodes the query parameters based on defined style and explode value
pub fn query_encode<T: serde::Serialize>(name: &str, value: &T, style: &str, explode: bool) -> Vec<String> {
    let value = match serde_json::to_value(value) {
        Ok(value) => value,
        Err(_) => return Vec::new(),
    };
    if value.is_null() {
        return Vec::new();
    }
    match style {
        "deepObject" if value.is_object() => parse_deep_object(name, &value)
            .into_iter()
            .map(|(key, member)| pair_encode(&key, &member))
            .collect(),

        "deepObject" => delimited_pair(name, &value, ","),

        "spaceDelimited" => delimited_pair(name, &value, "%20"),

        "pipeDelimited" => delimited_pair(name, &value, "%7C"),

        _ if explode => match &value {
            Value::Object(members) => members
                .iter()
                .filter(|(_, member)| !member.is_null())
                .map(|(key, member)| pair_encode(key, &value_to_string(member)))
                .collect(),
            Value::Array(members) => members
                .iter()
                .filter(|member| !member.is_null())
                .map(|member| pair_encode(name, &value_to_string(member)))
                .collect(),
            value => vec![pair_encode(name, &value_to_string(value))],
        },

        _ => delimited_pair(name, &value, ","),
    }
}

fn delimited_pair(name: &str, value: &Value, delimiter: &str) -> Vec<String> {
    let members: Vec<String> = match value {
        Value::Array(members) => members
            .iter()
            .filter(|member| !member.is_null())
            .map(|member| urlencode(value_to_string(member)))
            .collect(),
        Value::Object(entries) => entries
            .iter()
            .filter(|(_, member)| !member.is_null())
            .flat_map(|(key, member)| [urlencode(key), urlencode(value_to_string(member))])
            .collect(),
        value => return vec![pair_encode(name, &value_to_string(value))],
    };
    if members.is_empty() {
        return Vec::new();
    }
    vec![format!("{}={}", urlencode(name), members.join(delimiter))]
}

pub fn parse_deep_object(prefix: &str, value: &serde_json::Value) -> Vec<(String, String)> {
    if let serde_json::Value::Object(object) = value {
        let mut params = vec![];

        for (key, value) in object {
            if value.is_null() {
                // An undefined member generates no parameter.
                continue;
            }
            match value {
                serde_json::Value::Object(_) => params.append(&mut parse_deep_object(
                    &format!("{}[{}]", prefix, key),
                    value,
                )),
                serde_json::Value::Array(array) => {
                    for (i, value) in array.iter().enumerate() {
                        if value.is_null() {
                            continue;
                        }
                        let name = format!("{}[{}][{}]", prefix, key, i);
                        match value {
                            serde_json::Value::Object(_) => params.append(&mut parse_deep_object(&name, value)),
                            value => params.push((name, value_to_string(value))),
                        }
                    }
                },
                value => params.push((format!("{}[{}]", prefix, key), value_to_string(value))),
            }
        }

        return params;
    }

    unimplemented!("Only objects are supported with style=deepObject")
}
