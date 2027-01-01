package org.openapitools.api;

import org.junit.jupiter.api.Test;
import org.springframework.http.ResponseEntity;

import static org.junit.jupiter.api.Assertions.assertEquals;

class MessageApiControllerTest {
    @Test
    void forwardsToDelegateWithoutDefaultMethods() throws Exception {
        MessageApi api = new MessageApiController(id -> ResponseEntity.ok("Message " + id));
        assertEquals("Message 42", api.getMessage("42").getBody());
    }
}
