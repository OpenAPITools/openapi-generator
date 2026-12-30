package org.openapitools.server.api;

import jakarta.validation.ValidationException;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.util.Optional;

import static org.junit.jupiter.api.Assertions.assertThrows;

class ValidatorUtilsTest {

    @Test
    void inclusiveBoundsAcceptEqualValues() {
        var validator = ValidatorUtils.validator();
        validator.validateMin("count", Optional.of(0), 0, false);
        validator.validateMax("offset", Optional.of(4294967296L), 4294967296L, false);
        validator.validateMin("ratio", 0.1f, 0.1f, false);
        validator.validateMax("ratio", 0.9f, 0.9f, false);
        validator.validateMin("ratio", -0.0f, 0.0f, false);
        validator.validateMin("price", new BigDecimal("1.50"), "1.5", false);
        validator.validateMax("price", new BigDecimal("2.50"), "2.5", false);
        validator.execute();
    }

    @Test
    void missingRequiredValuesReportValidationErrors() {
        var validator = ValidatorUtils.validator();
        validator.require("count", (Integer) null);
        validator.validateMin("count", (Integer) null, 0, true);
        validator.validateMax("count", (Integer) null, 10, true);
        validator.require("score", (Double) null);
        validator.validateMin("score", (Double) null, 0.1d, true);
        validator.validateMax("score", (Double) null, 0.9d, true);
        assertThrows(ValidationException.class, validator::execute);
    }

    @Test
    void exclusiveFloatMinimumRejectsEquality() {
        var validator = ValidatorUtils.validator();
        validator.validateMin("ratio", 0.1f, 0.1f, true);
        assertThrows(ValidationException.class, validator::execute);
    }

    @Test
    void exclusiveFloatMaximumRejectsEquality() {
        var validator = ValidatorUtils.validator();
        validator.validateMax("ratio", 0.9f, 0.9f, true);
        assertThrows(ValidationException.class, validator::execute);
    }

    @Test
    void optionalDoubleMaximumChecksTheUpperBound() {
        var validator = ValidatorUtils.validator();
        validator.validateMax("score", Optional.<Double>empty(), 0.9d, true);
        validator.validateMax("score", Optional.of(0.8d), 0.9d, true);
        validator.execute();

        var invalid = ValidatorUtils.validator();
        invalid.validateMax("score", Optional.of(1.0d), 0.9d, true);
        assertThrows(ValidationException.class, invalid::execute);
    }
}
