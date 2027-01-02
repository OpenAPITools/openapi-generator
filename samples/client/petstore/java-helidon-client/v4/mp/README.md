# OpenAPI Petstore

This spec is mainly for testing Petstore server and contains fake endpoints, models. Please do not use this for any other purpose. Special characters: \" \\


## Overview
This project was generated using the Helidon OpenAPI Generator.

## Optional nullable properties

Jackson omits an unset property and writes an explicit JSON null when you pass `null` to its setter.
For example, `getNickname()` returns `null` in both cases. Use `getNickname_JsonNullable().isPresent()`
to distinguish them and `setNickname_JsonNullable(JsonNullable.undefined())` to omit the property again.
A schema default can supply an initial value.

Jersey's default Jackson provider discovers `JsonNullableModule` on the classpath.
If you supply an `ObjectMapper` through a `ContextResolver`, register `new JsonNullableModule()`
on that mapper along with your other modules before using the client.
