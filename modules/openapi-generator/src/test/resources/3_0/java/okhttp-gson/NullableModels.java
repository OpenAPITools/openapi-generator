import com.google.gson.Gson;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.openapitools.client.JSON;
import org.openapitools.client.model.Alternative;
import org.openapitools.client.model.Choice;
import org.openapitools.client.model.Contact;
import org.openapitools.client.model.Dog;
import org.openapitools.client.model.Habitat;
import org.openapitools.client.model.Defaults;
import org.openapitools.client.model.Envelope;
import org.openapitools.jackson.nullable.JsonNullable;

import java.util.Arrays;
import java.util.Collections;

import static org.testng.Assert.*;

public class NullableModels {
    public static void run() throws Exception {
        Contact contact = new Contact().phoneNumber(null);
        assertNotEquals(contact, new Contact());
        assertTrue(contact.getPhoneNumber_JsonNullable().isNull());
        JsonObject expected = JsonParser.parseString("{\"phone-number\":null}").getAsJsonObject();
        Envelope envelope = new Envelope().addContactsItem(contact).putByNameItem("home", contact)
                .choice(new Choice(contact)).alternative(new Alternative(contact))
                .putAdditionalProperty("extra", contact);
        Gson gson = JSON.getGson();
        JsonObject tree = JsonParser.parseString(gson.toJson(envelope)).getAsJsonObject();
        assertFalse(tree.has("name"));
        assertFalse(tree.has("additionalProperties"));
        assertEquals(tree.getAsJsonArray("contacts").get(0), expected);
        assertEquals(tree.getAsJsonObject("byName").get("home"), expected);
        assertEquals(tree.get("choice"), expected);
        assertEquals(tree.get("alternative"), expected);
        assertEquals(tree.get("extra"), expected);
        assertEquals(gson.toJsonTree(gson.fromJson(tree, Envelope.class).getContacts().get(0)), expected);
        Gson includeNulls = gson.newBuilder().serializeNulls().create();
        assertTrue(includeNulls.toJsonTree(envelope).getAsJsonObject().get("name").isJsonNull());
        assertFalse(includeNulls.toJsonTree(new Contact()).getAsJsonObject().has("phone-number"));

        for (Gson instance : new Gson[]{gson, new Gson()}) {
            Habitat habitat = new Habitat().pet(new Dog().sound("bark"));
            JsonObject pet = instance.toJsonTree(habitat).getAsJsonObject().getAsJsonObject("pet");
            assertEquals(pet.get("kind").getAsString(), "Dog");
            assertEquals(pet.get("sound").getAsString(), "bark");
            assertFalse(pet.has("name"));

            Defaults a = instance.fromJson("{}", Defaults.class);
            assertFalse(a.getEnabled());
            assertEquals(a.getCount().intValue(), 0);
            assertEquals(a.getTags(), Collections.singletonList("work"));
            assertTrue(a.getLabels().isEmpty());
            assertTrue(a.getVersion_JsonNullable().isUndefined());
            assertTrue(a.getToken_JsonNullable().isUndefined());
            assertTrue(a.getArbitrary_JsonNullable().isUndefined());
            assertFalse(instance.toJsonTree(a).getAsJsonObject().has("arbitrary"));
            assertTrue(new Defaults(null).getVersion_JsonNullable().isNull());
            assertFalse(Arrays.stream(Defaults.class.getMethods()).anyMatch(m -> m.getName().startsWith("setVersion")));
            a.addTagsItem("home");
            assertEquals(new Defaults().getTags(), Collections.singletonList("work"));
            Defaults b = instance.fromJson("{\"tags\":null,\"labels\":null}", Defaults.class);
            assertTrue(b.getTags_JsonNullable().isNull());
            b.addTagsItem("new").putLabelsItem("a", "b");
            assertEquals(b.getTags(), Collections.singletonList("new"));
            assertEquals(b.getLabels(), Collections.singletonMap("a", "b"));
            b.setTags_JsonNullable(JsonNullable.undefined());
            assertFalse(instance.toJsonTree(b).getAsJsonObject().has("tags"));
            b.addTagsItem("only");
            assertEquals(b.getTags(), Collections.singletonList("only"));
            assertEquals(instance.toJsonTree(a.custom(new byte[]{1})).getAsJsonObject().get("custom").getAsString(), "AQ==");
        }

        Defaults first = new Defaults().binary(new byte[]{1, 2});
        Defaults second = new Defaults().binary(new byte[]{1, 2});
        assertEquals(first, second);
        assertEquals(first.hashCode(), second.hashCode());
        assertNotEquals(first, second.binary(new byte[]{2, 1}));
        assertFalse(first.token("secret").toString().contains("secret"));
    }
}
