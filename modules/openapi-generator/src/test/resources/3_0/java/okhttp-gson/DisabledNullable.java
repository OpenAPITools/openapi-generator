import okhttp3.Request;
import okio.Buffer;
import org.openapitools.client.api.DefaultApi;
import org.openapitools.client.model.UpdateUserByIdRequest;

import static org.testng.Assert.*;

public class DisabledNullable {
    public static void run() throws Exception {
        UpdateUserByIdRequest body = new UpdateUserByIdRequest().id("123").email(null).phone(null);
        Request request = new DefaultApi().updateUserByIdCall("123", body, null).request();
        Buffer buffer = new Buffer();
        request.body().writeTo(buffer);
        assertEquals(buffer.readUtf8(), "{\"id\":\"123\"}");
    }
}
