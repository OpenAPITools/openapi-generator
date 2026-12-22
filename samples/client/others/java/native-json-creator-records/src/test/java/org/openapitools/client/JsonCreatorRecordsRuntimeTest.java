package org.openapitools.client;

import tools.jackson.databind.DatabindException;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.exc.MismatchedInputException;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.openapitools.client.model.*;

import java.util.List;

/**
 * Deserializes the models of a client generated with useRecords, to test which documents their records reject.
 * This file is written by hand.
 */
class JsonCreatorRecordsRuntimeTest {

    private final ObjectMapper json = new JSON().getMapper();

    private void assertMissing(String property, String document, Class<?> type) {
        MismatchedInputException e = Assertions.assertThrows(MismatchedInputException.class,
                () -> json.readValue(document, type), document);
        Assertions.assertTrue(e.getMessage().contains("Missing required creator property '" + property + "'"), e.getMessage());
    }

    /**
     * Reads the document, writes the result and reads it again.
     */
    private <T> T roundTrip(String document, Class<T> type) {
        T value = json.readValue(document, type);
        Assertions.assertEquals(value, json.readValue(json.writeValueAsString(value), type));
        return value;
    }

    @Test
    void oneOfWithoutDiscriminatorIsResolvedByTheRequiredComponents() {
        Assertions.assertInstanceOf(ServiceAuthor.class,
                json.readValue("{\"subject\":\"Jane\"}", Author.class).getActualInstance());
        Assertions.assertInstanceOf(UserAuthor.class,
                json.readValue("{\"id\":\"u-1\",\"domainId\":\"acme\"}", Author.class).getActualInstance());
        Assertions.assertThrows(DatabindException.class, () -> json.readValue("{\"id\":\"u-1\"}", Author.class));
    }

    @Test
    void recordWithASingleComponentRejectsItsAbsence() {
        Assertions.assertTrue(ServiceAuthor.class.isRecord());
        Assertions.assertEquals("Jane", roundTrip("{\"subject\":\"Jane\"}", ServiceAuthor.class).subject());
        assertMissing("subject", "{}", ServiceAuthor.class);
    }

    @Test
    void requiredWriteOnlyPropertyMayBeAbsentFromAResponse() {
        Assertions.assertNull(roundTrip("{\"login\":\"l\"}", Account.class).password());
        assertMissing("login", "{\"password\":\"p\"}", Account.class);
    }

    @Test
    void requiredNullablePropertyMustBePresentButMayBeNull() {
        Assertions.assertNull(roundTrip("{\"value\":null}", NullableRequired.class).value());
        assertMissing("value", "{}", NullableRequired.class);
    }

    @Test
    void propertiesRequiredByOnlyOneChoiceAreNotEnforced() {
        roundTrip("{\"id\":\"1\",\"phone\":\"p\"}", Contact.class);
        roundTrip("{\"id\":\"1\",\"email\":\"e\"}", Contact.class);
        assertMissing("id", "{\"phone\":\"p\"}", Contact.class);
    }

    @Test
    void absentOptionalPropertyKeepsItsDefault() {
        Assertions.assertEquals("fresh", json.readValue("{\"id\":\"1\"}", ReadOnlyDefault.class).state());
        assertMissing("id", "{\"state\":\"used\"}", ReadOnlyDefault.class);
    }

    @Test
    void requiredListMustBePresent() {
        Assertions.assertEquals(List.of("a"), roundTrip("{\"id\":\"1\",\"entries\":[\"a\"]}", WrappedEntries.class).entries());
        assertMissing("entries", "{\"id\":\"1\"}", WrappedEntries.class);
    }

    @Test
    void enumAsStringStaysAClassWhichValidatesTheValue() {
        Assertions.assertFalse(Paint.class.isRecord());
        roundTrip("{\"color\":\"red\"}", Paint.class);
        Assertions.assertThrows(DatabindException.class, () -> json.readValue("{\"color\":\"purple\"}", Paint.class));
    }

    @Test
    void modelsWithInheritanceStayClassesAndAreStillEnforced() {
        Assertions.assertFalse(RedeclareChild.class.isRecord());
        assertMissing("name", "{\"kind\":\"RedeclareChild\"}", RedeclareChild.class);
        assertMissing("note", "{\"kind\":\"TightenChild\",\"comment\":\"c\"}", TightenChild.class);
    }
}
