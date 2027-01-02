import com.fasterxml.jackson.databind.ObjectMapper;
import jakarta.ws.rs.ext.ContextResolver;
import org.eclipse.microprofile.rest.client.RestClientBuilder;
import org.openapitools.client.api.EchoApi;
import org.openapitools.jackson.nullable.JsonNullableModule;

import java.net.URI;

class ClientTest extends NullableHttpTest {
    @Override
    Echo client(URI address, ObjectMapper mapper) {
        RestClientBuilder builder = RestClientBuilder.newBuilder().baseUri(address);
        if (mapper != null) {
            mapper.registerModule(new JsonNullableModule());
            builder.register(new ContextResolver<ObjectMapper>() {
                @Override
                public ObjectMapper getContext(Class<?> type) {
                    return mapper;
                }
            });
        }
        return builder.build(EchoApi.class)::echo;
    }
}
