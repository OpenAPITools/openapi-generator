package org.openapitools.client;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.JsonMappingException;
import com.fasterxml.jackson.databind.exc.MismatchedInputException;
import com.fasterxml.jackson.dataformat.xml.XmlMapper;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.openapitools.client.model.*;

import java.util.Arrays;
import java.util.List;

/**
 * Deserializes the generated models, to test what their {@code @JsonCreator} constructors do at runtime.
 * This file is written by hand.
 */
class JsonCreatorRuntimeTest {

    private final ObjectMapper json = new JSON().getMapper();
    private final ObjectMapper xml = new XmlMapper();

    private void assertMissing(ObjectMapper mapper, String property, String document, Class<?> type) {
        MismatchedInputException e = Assertions.assertThrows(MismatchedInputException.class,
                () -> mapper.readValue(document, type), document);
        Assertions.assertTrue(e.getMessage().contains("Missing required creator property '" + property + "'"), e.getMessage());
    }

    /**
     * Reads the document, writes the result and reads it again.
     */
    private <T> T roundTrip(ObjectMapper mapper, String document, Class<T> type) throws Exception {
        T value = mapper.readValue(document, type);
        Assertions.assertEquals(value, mapper.readValue(mapper.writeValueAsString(value), type));
        return value;
    }

    @Test
    void oneOfWithoutDiscriminatorIsResolvedByTheRequiredProperties() throws Exception {
        Assertions.assertInstanceOf(ServiceAuthor.class,
                json.readValue("{\"subject\":\"Jane\"}", Author.class).getActualInstance());
        Assertions.assertInstanceOf(UserAuthor.class,
                json.readValue("{\"id\":\"u-1\",\"domainId\":\"acme\"}", Author.class).getActualInstance());
        Assertions.assertThrows(JsonMappingException.class, () -> json.readValue("{\"id\":\"u-1\"}", Author.class));
    }

    @Test
    void redeclaredPropertyStaysRequired() throws Exception {
        assertMissing(json, "name", "{\"kind\":\"RedeclareChild\"}", RedeclareChild.class);
        assertMissing(json, "name", "{\"kind\":\"RedeclareGrandChild\"}", RedeclareGrandChild.class);
        // also if the subtype is selected by the discriminator
        assertMissing(json, "name", "{\"kind\":\"RedeclareChild\"}", RedeclareBase.class);

        Assertions.assertEquals("n",
                roundTrip(json, "{\"kind\":\"RedeclareChild\",\"name\":\"n\"}", RedeclareChild.class).getName());
        Assertions.assertInstanceOf(RedeclareGrandChild.class,
                roundTrip(json, "{\"kind\":\"RedeclareGrandChild\",\"name\":\"n\"}", RedeclareBase.class));
    }

    @Test
    void childCanMakeInheritedPropertiesRequired() throws Exception {
        String complete = "{\"kind\":\"TightenChild\",\"note\":\"n\",\"comment\":\"c\"}";
        Assertions.assertEquals("n", roundTrip(json, complete, TightenChild.class).getNote());
        Assertions.assertInstanceOf(TightenChild.class, roundTrip(json, complete, TightenBase.class));
        assertMissing(json, "note", "{\"kind\":\"TightenChild\",\"comment\":\"c\"}", TightenChild.class);
        assertMissing(json, "comment", "{\"kind\":\"TightenChild\",\"note\":\"n\"}", TightenChild.class);
        assertMissing(json, "note", "{\"kind\":\"TightenGrandChild\",\"comment\":\"c\",\"extra\":\"e\"}", TightenGrandChild.class);
        roundTrip(json, "{\"kind\":\"TightenGrandChild\",\"note\":\"n\",\"comment\":\"c\",\"extra\":\"e\"}", TightenGrandChild.class);
        // the parent does not require them
        roundTrip(json, "{\"kind\":\"TightenBase\"}", TightenBase.class);
    }

    @Test
    void propertiesRequiredByOnlyOneChoiceAreNotEnforced() throws Exception {
        roundTrip(json, "{\"kind\":\"ChoiceChild\",\"id\":\"1\",\"phone\":\"p\"}", ChoiceChild.class);
        roundTrip(json, "{\"kind\":\"ChoiceChild\",\"id\":\"1\",\"email\":\"e\"}", ChoiceChild.class);
        roundTrip(json, "{\"kind\":\"ChoiceRedeclare\",\"phone\":\"p\"}", ChoiceRedeclare.class);
        // an explicit null is written again, as without generateJsonCreator
        ChoiceChild withNull = json.readValue("{\"kind\":\"ChoiceChild\",\"id\":\"1\",\"phone\":null}", ChoiceChild.class);
        Assertions.assertTrue(json.writeValueAsString(withNull).contains("\"phone\":null"), json.writeValueAsString(withNull));
        // what applies unconditionally still is
        assertMissing(json, "id", "{\"kind\":\"ChoiceChild\",\"phone\":\"p\"}", ChoiceChild.class);
    }

    @Test
    void requiredNullablePropertyMustBePresentButMayBeNull() throws Exception {
        Assertions.assertNull(roundTrip(json, "{\"kind\":\"NullableChild\",\"label\":null}", NullableChild.class).getLabel());
        assertMissing(json, "label", "{\"kind\":\"NullableChild\"}", NullableChild.class);
        Assertions.assertNull(roundTrip(json, "{\"kind\":\"TightenChild\",\"note\":\"n\",\"comment\":null}",
                TightenChild.class).getComment());
    }

    @Test
    void requiredWriteOnlyPropertyMayBeAbsentFromAResponse() throws Exception {
        Assertions.assertNull(roundTrip(json, "{\"login\":\"l\"}", Account.class).getPassword());
        assertMissing(json, "login", "{\"password\":\"p\"}", Account.class);
    }

    @Test
    void enumAsStringIsValidated() throws Exception {
        roundTrip(json, "{\"color\":\"red\"}", Paint.class);
        JsonMappingException e = Assertions.assertThrows(JsonMappingException.class,
                () -> json.readValue("{\"color\":\"purple\"}", Paint.class));
        Assertions.assertTrue(e.getMessage().contains("purple is invalid"), e.getMessage());
        // like the setter, it rejects null if the schema does not allow it
        Assertions.assertThrows(JsonMappingException.class, () -> json.readValue("{\"color\":null}", Paint.class));
    }

    @Test
    void absentOptionalPropertyKeepsItsDefault() throws Exception {
        Assertions.assertEquals("fresh", json.readValue("{\"id\":\"1\"}", ReadOnlyDefault.class).getState());
        Assertions.assertEquals("used", json.readValue("{\"id\":\"1\",\"state\":\"used\"}", ReadOnlyDefault.class).getState());
        // a nullable property can be null, which the constructor cannot tell apart from absent
        Assertions.assertNull(json.readValue("{\"id\":\"1\",\"origin\":null}", ReadOnlyDefault.class).getOrigin());
    }

    @Test
    void wrappedListWithTheSameNameForWrapperAndItems() throws Exception {
        String document = "<WrappedSameName><entry><entry>a</entry><entry>b</entry></entry></WrappedSameName>";
        Assertions.assertEquals(Arrays.asList("a", "b"), roundTrip(xml, document, WrappedSameName.class).getEntry());
        assertMissing(xml, "entry", "<WrappedSameName/>", WrappedSameName.class);
    }

    @Test
    void wrappedListWithAnXmlNameDifferingFromTheJsonName() throws Exception {
        String document = "<WrappedOtherJsonName><vals><vals>a</vals></vals></WrappedOtherJsonName>";
        Assertions.assertEquals(List.of("a"), roundTrip(xml, document, WrappedOtherJsonName.class).getValues());
        Assertions.assertEquals(List.of("a"), roundTrip(json, "{\"values\":[\"a\"]}", WrappedOtherJsonName.class).getValues());
        assertMissing(json, "values", "{}", WrappedOtherJsonName.class);
    }

    @Test
    void wrappedListWithItemNameDifferingFromTheWrapperName() throws Exception {
        String document = "<WrappedEntries id=\"1\"><entries><entry>a</entry><entry>b</entry></entries>"
                + "<tags><tag>t</tag></tags></WrappedEntries>";
        WrappedEntries value = roundTrip(xml, document, WrappedEntries.class);
        Assertions.assertEquals(Arrays.asList("a", "b"), value.getEntries());
        Assertions.assertEquals(List.of("t"), value.getTags());
        Assertions.assertTrue(xml.writeValueAsString(value)
                .contains("<entries><entry>a</entry><entry>b</entry></entries>"));
        roundTrip(json, "{\"id\":\"1\",\"entries\":[\"a\"]}", WrappedEntries.class);

        // the other required properties are still enforced ...
        assertMissing(xml, "id", "<WrappedEntries><entries><entry>a</entry></entries></WrappedEntries>", WrappedEntries.class);
        // ... but the list itself cannot be, which the generator warns about
        Assertions.assertDoesNotThrow(() -> json.readValue("{\"id\":\"1\"}", WrappedEntries.class));
    }

    @Test
    void readOnlyWrappedList() throws Exception {
        String document = "<ReadOnlyWrappedEntries><id>1</id><entries><entry>a</entry></entries></ReadOnlyWrappedEntries>";
        Assertions.assertEquals(List.of("a"), roundTrip(xml, document, ReadOnlyWrappedEntries.class).getEntries());
    }

    @Test
    void inheritedWrappedList() throws Exception {
        String document = "<WrappedChild><kind>WrappedChild</kind><extra>e</extra>"
                + "<entries><entry>a</entry></entries></WrappedChild>";
        Assertions.assertEquals(List.of("a"), roundTrip(xml, document, WrappedChild.class).getEntries());
        assertMissing(json, "extra", "{\"kind\":\"WrappedChild\",\"entries\":[\"a\"]}", WrappedChild.class);
    }
}
