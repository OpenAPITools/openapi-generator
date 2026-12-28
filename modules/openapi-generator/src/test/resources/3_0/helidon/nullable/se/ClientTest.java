import com.fasterxml.jackson.databind.ObjectMapper;
import org.openapitools.client.ApiClient;
import org.openapitools.client.api.EchoApiImpl;
import org.openapitools.client.model.Patch;

import java.net.URI;
import java.util.concurrent.CompletionStage;

import static org.junit.jupiter.api.Assertions.assertEquals;

class ClientTest extends NullableHttpTest {
    @Override
    Echo client(URI address, ObjectMapper mapper) {
        ApiClient.Builder builder = ApiClient.builder();
        if (mapper != null) {
            builder.objectMapper(mapper);
        }
        var modules = mapper == null ? null : java.util.Set.copyOf(mapper.getRegisteredModuleIds());
        builder.webClientBuilder().baseUri(address.toString());
        EchoApiImpl api = EchoApiImpl.create(builder.build());
        if (mapper != null) {
            assertEquals(modules, mapper.getRegisteredModuleIds());
        }
        return patch -> {
            Object result = api.echo(patch).result();
            // Helidon 3 returns Single<Patch> and Helidon 4 returns Patch.
            return (Patch) (result instanceof CompletionStage<?> stage ? stage.toCompletableFuture().get() : result);
        };
    }
}
