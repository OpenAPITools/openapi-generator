import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.SerializationFeature;
import com.fasterxml.jackson.datatype.jsr310.JavaTimeModule;
import org.openapitools.client.model.*;
import org.openapitools.jackson.nullable.JsonNullable;
import org.openapitools.jackson.nullable.JsonNullableModule;

import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.OffsetDateTime;
import java.util.List;
import java.util.Set;
import java.util.concurrent.Callable;

import static org.testng.Assert.*;

public class ModelChecks implements Callable<Void> {
    private final ObjectMapper mapper = new ObjectMapper()
            .registerModule(new JavaTimeModule())
            .registerModule(new JsonNullableModule())
            .disable(SerializationFeature.WRITE_DATES_AS_TIMESTAMPS)
            .enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION)
            .setSerializationInclusion(JsonInclude.Include.NON_NULL);

    @Override
    public Void call() throws Exception {
        Patch patch = new Patch();
        check(patch, JsonNullable.undefined(), "{}");
        patch.setNickname(null);
        check(patch, JsonNullable.of(null), "{\"nickname\":null}");
        patch.setNickname("Alice");
        check(patch, JsonNullable.of("Alice"), "{\"nickname\":\"Alice\"}");
        patch.setNickname_JsonNullable(JsonNullable.undefined());
        check(patch, JsonNullable.undefined(), "{}");
        check(patch.nickname(null), JsonNullable.of(null), "{\"nickname\":null}");

        assertEquals(Profile.class.getMethod("getId").getReturnType(), Integer.class);
        assertEquals(Profile.class.getMethod("getMiddleName").getReturnType(), String.class);
        for (String name : List.of("Id", "MiddleName", "Description")) {
            expectThrows(NoSuchMethodException.class, () -> Profile.class.getMethod("get" + name + "_JsonNullable"));
        }
        expectThrows(NoSuchMethodException.class, () -> Profile.class.getMethod("setServerId", String.class));
        expectThrows(NoSuchMethodException.class, () -> Profile.class.getMethod("setServerId_JsonNullable", JsonNullable.class));
        expectThrows(NoSuchMethodException.class, () -> Profile.class.getMethod("serverId", String.class));

        Profile profile = mapper.readValue("{\"server-id\":null,\"display-name\":\"A\"}", Profile.class);
        assertEquals(profile.getServerId_JsonNullable(), JsonNullable.of(null));
        assertEquals(profile.getDisplayName(), "A");
        assertEquals(profile.getActive_JsonNullable(), JsonNullable.of(false));
        assertEquals(profile.getRetries_JsonNullable(), JsonNullable.of(3));
        assertEquals(mapper.readValue("{\"retries\":null}", Profile.class).getRetries_JsonNullable(), JsonNullable.of(null));
        assertEquals(profile.getAliases(), List.of("initial"));
        profile.id(1).middleName(null).password("secret").status(Profile.StatusEnum.IN_PROGRESS).role(Role.MEMBER)
                .birthday(LocalDate.parse("2000-01-02")).updated(OffsetDateTime.parse("2024-01-01T10:00:00Z"))
                .score(new BigDecimal("1.5")).detail(new Detail().name("one"));
        assertFalse(profile.toString().contains("secret"));

        Detail item = new Detail().name("two");
        profile.addAliasesItem("second");
        assertEquals(profile.getAliases(), List.of("initial", "second"));
        profile.aliases(null).addAliasesItem("new");
        assertEquals(profile.getAliases(), List.of("new"));
        profile.addTagsItem("a").addTagsItem("a").addTagsItem("b");
        assertEquals(profile.getTags(), Set.of("a", "b"));
        profile.tags(null).addTagsItem("again");
        assertEquals(profile.getTags(), Set.of("again"));
        profile.putDetailsItem("a", item).putDetailsItem("b", item);
        assertEquals(profile.getDetails().size(), 2);
        profile.details(null).putDetailsItem("c", item);
        assertEquals(profile.getDetails().keySet(), Set.of("c"));
        profile.addGroupsItem(List.of(item)).addGroupsItem(List.of(item));
        assertEquals(profile.getGroups().size(), 2);

        String json = mapper.writeValueAsString(profile);
        JsonNode tree = mapper.readTree(json);
        assertTrue(tree.path("server-id").isNull());
        assertEquals(tree.path("display-name").asText(), "A");
        assertFalse(tree.has("displayName"));
        assertEquals(tree.path("status").asText(), "in-progress");
        assertEquals(tree.path("role").asText(), "member");
        assertEquals(tree.path("password").asText(), "secret");
        assertTrue(tree.path("middleName").isNull());
        assertFalse(tree.has("description"));
        Profile copy = mapper.readValue(json, Profile.class);
        assertEquals(copy.getGroups().get(0).get(0).getName(), "two");
        assertEquals(copy.getDetails().get("c").getName(), "two");
        assertEquals(copy.getDetail().getName(), "one");
        assertEquals(copy.getBirthday(), profile.getBirthday());
        assertEquals(copy.getUpdated(), profile.getUpdated());
        assertEquals(copy.getScore(), profile.getScore());
        assertEquals(mapper.readTree(mapper.writeValueAsString(copy)), tree);

        Child child = mapper.readValue("{\"kind\":\"Child\",\"inherited\":null}", Child.class);
        assertEquals(child.getInherited_JsonNullable(), JsonNullable.of(null));
        assertFalse(child.getExtra_JsonNullable().isPresent());
        assertTrue(mapper.readTree(mapper.writeValueAsString(child)).path("inherited").isNull());

        Profile enums = mapper.readValue("{\"states\":[\"in-progress\"],\"level\":2}", Profile.class);
        assertEquals(enums.getStates(), List.of(Profile.StatesEnum.IN_PROGRESS));
        assertEquals(enums.getLevel(), Level.NUMBER_2);
        JsonNode values = mapper.readTree(mapper.writeValueAsString(enums));
        assertEquals(values.at("/states/0").asText(), "in-progress");
        assertTrue(values.get("level").isInt());

        // Models with additionalProperties extend HashMap, including the petstore's NullableClass.
        Extensible extensible = mapper.readValue("{\"nick-name\":null,\"other\":\"keep\"}", Extensible.class);
        assertEquals(extensible.getNickName_JsonNullable(), JsonNullable.of(null));
        assertEquals(extensible.get("other"), "keep");
        extensible.put("nick-name", "must not shadow the declared property");
        extensible.setNickName("Alice");
        assertEquals(mapper.readTree(mapper.writeValueAsString(extensible)),
                mapper.readTree("{\"nick-name\":\"Alice\",\"other\":\"keep\"}"));
        return null;
    }

    private void check(Patch patch, JsonNullable<String> expected, String json) throws Exception {
        assertEquals(patch.getNickname(), expected.orElse(null));
        assertEquals(patch.getNickname_JsonNullable(), expected);
        assertEquals(mapper.writeValueAsString(patch), json);
        Patch copy = mapper.readValue(json, Patch.class);
        assertEquals(copy.getNickname_JsonNullable(), expected);
        assertEquals(mapper.writeValueAsString(copy), json);
    }
}
