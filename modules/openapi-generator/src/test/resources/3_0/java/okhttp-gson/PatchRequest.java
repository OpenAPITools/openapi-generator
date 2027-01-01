import com.google.gson.Gson;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import okhttp3.Request;
import okio.Buffer;
import org.openapitools.client.JSON;
import org.openapitools.jackson.nullable.JsonNullable;
import org.openapitools.client.api.DefaultApi;
import org.openapitools.client.model.UpdateUserByIdRequest;

import static org.testng.Assert.*;

public class PatchRequest {
    public static void run() throws Exception {
        UpdateUserByIdRequest body = new UpdateUserByIdRequest().id("123");
        check(body, "{\"id\":\"123\",\"email\":null}");
        body.setEmail(null);
        body.setPhone(null);
        check(body, "{\"id\":\"123\",\"email\":null,\"phone\":null}");
        body.setPhone("555");
        check(body, "{\"id\":\"123\",\"email\":null,\"phone\":\"555\"}");
        body.phone(null);
        check(body, "{\"id\":\"123\",\"email\":null,\"phone\":null}");
        body.setPhone_JsonNullable(JsonNullable.undefined());
        check(body, "{\"id\":\"123\",\"email\":null}");
    }

    private static void check(UpdateUserByIdRequest body, String json) throws Exception {
        Request request = new DefaultApi().updateUserByIdCall("123", body, null).request();
        assertEquals(request.method(), "PATCH");
        assertEquals(request.url().encodedPath(), "/users/123");
        Buffer buffer = new Buffer();
        request.body().writeTo(buffer);
        JsonObject expected = JsonParser.parseString(json).getAsJsonObject();
        assertEquals(JsonParser.parseString(buffer.readUtf8()), expected);
        for (Gson gson : new Gson[]{JSON.getGson(), new Gson()}) {
            assertEquals(gson.toJsonTree(body), expected);
            UpdateUserByIdRequest copy = gson.fromJson(json, UpdateUserByIdRequest.class);
            assertEquals(copy, body);
            assertEquals(copy.hashCode(), body.hashCode());
            assertEquals(copy.getPhone_JsonNullable().isUndefined(), !expected.has("phone"));
            assertEquals(copy.getPhone_JsonNullable().isNull(), expected.has("phone") && expected.get("phone").isJsonNull());
            assertEquals(copy.getPhone(), body.getPhone());
        }
    }
}
