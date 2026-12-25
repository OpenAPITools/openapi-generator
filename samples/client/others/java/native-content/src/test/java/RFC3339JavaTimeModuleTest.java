import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.SerializationFeature;
import com.fasterxml.jackson.datatype.jsr310.JavaTimeModule;
import org.junit.jupiter.api.Test;
import org.openapitools.client.RFC3339JavaTimeModule;

import java.time.Instant;
import java.time.OffsetDateTime;
import java.time.ZonedDateTime;

import static org.junit.jupiter.api.Assertions.assertEquals;

class RFC3339JavaTimeModuleTest {
    private <T> void assertParsing(Class<T> type, T expected) throws Exception {
        RFC3339JavaTimeModule module = new RFC3339JavaTimeModule();
        // The same module must install its deserializers on every mapper registration.
        for (int i = 0; i < 2; i++) {
            ObjectMapper mapper = new ObjectMapper()
                    .registerModule(new JavaTimeModule())
                    .registerModule(module)
                    .disable(SerializationFeature.WRITE_DATES_AS_TIMESTAMPS);
            assertEquals(expected, mapper.readValue("\"2026-12-09T12:34:56Z\"", type));
            assertEquals(expected, mapper.readValue("\"2026-12-09 12:34:56Z\"", type));
            assertEquals(expected, mapper.readValue(mapper.writeValueAsString(expected), type));
        }
    }

    @Test
    void parsesInstant() throws Exception {
        assertParsing(Instant.class, Instant.parse("2026-12-09T12:34:56Z"));
    }

    @Test
    void parsesOffsetDateTime() throws Exception {
        assertParsing(OffsetDateTime.class, OffsetDateTime.parse("2026-12-09T12:34:56Z"));
    }

    @Test
    void parsesZonedDateTime() throws Exception {
        assertParsing(ZonedDateTime.class, ZonedDateTime.parse("2026-12-09T12:34:56Z"));
    }
}
