package org.openapitools.client.api;

import org.openapitools.client.ApiClient;
import org.openapitools.client.model.HeaderArg;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.BeforeEach;

import java.time.LocalDate;
import java.time.OffsetDateTime;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * API tests for DefaultApi
 */
class DefaultApiTest {

    private DefaultApi api;

    @BeforeEach
    public void setup() {
        api = new ApiClient().buildClient(DefaultApi.class);
    }

    
    /**
     * 
     *
     * 
     */
    @Test
    void getArrayTest() {
        List<HeaderArg> xJsonArray = null;
        // api.getArray(xJsonArray);

        // TODO: test validations
    }

    
    /**
     * 
     *
     * 
     */
    @Test
    void getMetadataTest() {
        HeaderArg xJsonArg = null;
        String xPlain = null;
        // api.getMetadata(xJsonArg, xPlain);

        // TODO: test validations
    }

    
}
