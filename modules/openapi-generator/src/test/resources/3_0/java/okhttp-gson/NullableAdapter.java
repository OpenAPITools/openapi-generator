import com.google.gson.Gson;
import com.google.gson.GsonBuilder;
import com.google.gson.TypeAdapter;
import com.google.gson.annotations.JsonAdapter;
import com.google.gson.stream.JsonReader;
import com.google.gson.stream.JsonWriter;
import org.openapitools.client.JSON.NullableAdapterFactory;
import org.openapitools.jackson.nullable.JsonNullable;

import java.io.IOException;
import java.io.StringWriter;
import java.util.List;

import static org.testng.Assert.*;

public class NullableAdapter {
    static class Value {
        String text;
    }

    static class Model {
        @JsonAdapter(value = NullableAdapterFactory.class, nullSafe = false)
        JsonNullable<List<Value>> values = JsonNullable.undefined();
        @JsonAdapter(value = NullableAdapterFactory.class, nullSafe = false)
        String required;
        String other;
    }

    public static void run() throws Exception {
        Gson gson = new GsonBuilder().registerTypeAdapter(Value.class, new TypeAdapter<Value>() {
            public Value read(JsonReader in) throws IOException {
                Value value = new Value();
                value.text = in.nextString();
                return value;
            }

            public void write(JsonWriter out, Value value) throws IOException {
                if (value.text == null) {
                    throw new IOException("missing text");
                }
                out.value(value.text);
            }
        }).create();

        Model model = gson.fromJson("{}", Model.class);
        assertTrue(model.values.isUndefined());
        assertEquals(gson.toJson(model), "{\"required\":null}");
        assertEquals(gson.newBuilder().serializeNulls().create().toJson(model), "{\"required\":null,\"other\":null}");
        model = gson.fromJson("{\"values\":null}", Model.class);
        assertTrue(model.values.isNull());
        assertEquals(gson.toJson(model), "{\"values\":null,\"required\":null}");

        String json = "{\"values\":[\"test\"],\"required\":\"ok\"}";
        Model populated = gson.fromJson(json, Model.class);
        assertTrue(populated.values.isNonNull());
        assertEquals(populated.values.get().get(0).text, "test");
        assertEquals(gson.toJson(populated), json);
        populated.values.get().get(0).text = null;
        JsonWriter writer = gson.newJsonWriter(new StringWriter());
        assertThrows(IOException.class, () -> gson.getAdapter(Model.class).write(writer, populated));
        assertFalse(writer.getSerializeNulls());

        for (boolean serializeNulls : new boolean[]{true, false}) {
            JsonWriter failing = new JsonWriter(new StringWriter()) {
                @Override
                public JsonWriter nullValue() throws IOException {
                    throw new IOException("cannot write null");
                }
            };
            failing.setSerializeNulls(serializeNulls);
            Model input = new Model();
            input.values = serializeNulls ? JsonNullable.undefined() : JsonNullable.ofNull();
            assertThrows(IOException.class, () -> gson.getAdapter(Model.class).write(failing, input));
            assertEquals(failing.getSerializeNulls(), serializeNulls);
        }
    }
}
