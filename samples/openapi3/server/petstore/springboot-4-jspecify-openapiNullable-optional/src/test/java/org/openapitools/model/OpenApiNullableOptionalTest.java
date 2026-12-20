package org.openapitools.model;

import static org.assertj.core.api.Assertions.assertThat;

import jakarta.validation.ConstraintViolation;
import jakarta.validation.Validation;
import jakarta.validation.Validator;
import java.util.Set;
import java.util.stream.Collectors;
import org.junit.jupiter.api.Test;
import org.openapitools.jackson.nullable.JsonNullable;
import org.openapitools.jackson.nullable.JsonNullableJackson3Module;
import tools.jackson.databind.json.JsonMapper;

/**
 * openApiNullable=optional: an optional property is absent, null or a value, and validation only rejects an
 * explicit null where the schema does not allow it.
 */
class OpenApiNullableOptionalTest {

    private static final String REQUIRED_FOO = "\"requiredDt\":\"2024-01-01T00:00:00Z\",\"requiredColor\":\"red\"";

    private final JsonMapper mapper = JsonMapper.builder().addModule(new JsonNullableJackson3Module()).build();
    private final Validator validator = Validation.buildDefaultValidatorFactory().getValidator();

    @Test
    void absentOptionalPropertiesStayUndefinedAndAreValid() {
        Foo foo = mapper.readValue("{" + REQUIRED_FOO + "}", Foo.class);

        assertThat(foo.getDt()).isEqualTo(JsonNullable.undefined());
        assertThat(foo.getNullableDt()).isEqualTo(JsonNullable.undefined());
        assertThat(foo.getColor()).isEqualTo(JsonNullable.undefined());
        assertThat(violatedProperties(foo)).isEmpty();
    }

    @Test
    void explicitNullIsRejectedOnlyWhereNotNullable() {
        Foo foo = mapper.readValue("{" + REQUIRED_FOO + ",\"dt\":null,\"nullableDt\":null}", Foo.class);

        assertThat(foo.getDt()).isEqualTo(JsonNullable.of(null));
        assertThat(foo.getNullableDt()).isEqualTo(JsonNullable.of(null));
        assertThat(violatedProperties(foo)).containsExactly("dt");
    }

    @Test
    void constraintsApplyToPresentValues() {
        Foo foo = mapper.readValue("{" + REQUIRED_FOO + ",\"listMinIntems\":[]}", Foo.class);

        assertThat(violatedProperties(foo)).containsExactly("listMinIntems");
    }

    @Test
    void requiredNullablePropertyAcceptsExplicitNull() {
        RequiredAndNullable value = mapper.readValue("{\"str\":null,\"file\":null,\"color\":null,\"onlyRequired\":\"x\",\"list\":null}", RequiredAndNullable.class);

        assertThat(value.getStr()).isNull();
        assertThat(violatedProperties(value)).isEmpty();
    }

    private Set<String> violatedProperties(Object value) {
        Set<ConstraintViolation<Object>> violations = validator.validate(value);
        return violations.stream().map(violation -> violation.getPropertyPath().toString()).collect(Collectors.toSet());
    }
}
