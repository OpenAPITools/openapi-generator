/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at http://www.apache.org/licenses/LICENSE-2.0
 */
package org.openapitools.codegen.java;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.google.gson.Gson;
import com.google.gson.GsonBuilder;
import com.google.gson.JsonParseException;
import com.google.gson.TypeAdapterFactory;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import javax.tools.ToolProvider;
import java.io.ByteArrayOutputStream;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;
import static org.openapitools.codegen.TestUtils.newTempFolder;
import static org.testng.Assert.assertEquals;
import static org.testng.Assert.expectThrows;

public class JavaOneOfInterfacesTest {
    private static final String PACKAGE = "org.openapitools.client.model.";
    private static final List<String> MODELS = List.of("Contact", "Location", "FullParty", "City", "Country",
            "Email", "Phone", "PostalAddress");
    private static final String PARTY = "{\"partyContacts\":[{\"kind\":\"Email\",\"emailAddress\":\"a@example.org\"},"
            + "{\"kind\":\"Phone\",\"phoneNumber\":\"123\"},{\"kind\":\"PostalAddress\",\"street\":\"Main\"}]}";

    @DataProvider
    public Object[][] libraries() {
        return new Object[][]{{"jersey2"}, {"jersey3"}, {"native"}, {"okhttp-gson"}};
    }

    private Path generate(String library, Map<String, Object> options) {
        Path output = newTempFolder();
        CodegenConfigurator config = new CodegenConfigurator().setGeneratorName("java").setLibrary(library)
                .setInputSpec("src/test/resources/3_0/java/oneof-interfaces.yaml").setOutputDir(output.toString())
                .setAdditionalProperties(options);
        new DefaultGenerator().opts(config.toClientOptInput()).generate();
        return output.resolve("src/main/java/org/openapitools/client");
    }

    @Test(dataProvider = "libraries")
    public void objectInterfaces(String library) throws Exception {
        Path client = generate(library, Map.of("useOneOfInterfaces", true, "useDeductionForOneOfInterfaces", true));
        Path models = client.resolve("model");
        assertThat(models.resolve("Contact.java")).content().contains("public interface Contact");
        assertThat(models.resolve("Location.java")).content().contains("public interface Location");
        assertThat(models.resolve("CityOrCode.java")).content().contains("extends AbstractOpenApiSchema");
        assertThat(models.resolve("CountryOrList.java")).content().contains("extends AbstractOpenApiSchema");
        assertThat(models.resolve("City.java")).content().contains("implements Location").doesNotContain("CityOrCode");
        assertThat(models.resolve("Country.java")).content().contains("implements Location").doesNotContain("CountryOrList");
        verifyRoundTrip(library, client, true);
    }

    @Test(dataProvider = "libraries")
    public void discriminatorLookupWithoutDeduction(String library) throws Exception {
        Path client = generate(library, Map.of("useOneOfInterfaces", true, "legacyDiscriminatorBehavior", false,
                "useOneOfDiscriminatorLookup", true, "supportUrlQuery", false));
        assertThat(client.resolve("model/Location.java")).content()
                .contains("public interface Location").doesNotContain("@JsonTypeInfo", "toUrlQueryString");
        verifyRoundTrip(library, client, false);
    }

    private void verifyRoundTrip(String library, Path client, boolean deduction) throws Exception {
        try (URLClassLoader loader = compileModels(client)) {
            Class<?> partyType = loader.loadClass(PACKAGE + "FullParty");
            Class<?> location = loader.loadClass(PACKAGE + "Location");
            ObjectMapper mapper = new ObjectMapper();
            mapper.setTypeFactory(mapper.getTypeFactory().withClassLoader(loader));
            Object party;
            String json;
            String city = "{\"cityName\":\"Prague\"}";
            if ("okhttp-gson".equals(library)) {
                GsonBuilder builder = new GsonBuilder();
                for (String name : MODELS) {
                    builder.registerTypeAdapterFactory((TypeAdapterFactory) loader.loadClass(PACKAGE + name + "$CustomTypeAdapterFactory")
                            .getConstructor().newInstance());
                }
                Gson gson = builder.create();
                party = gson.fromJson(PARTY, partyType);
                json = gson.toJson(party);
                Object decoded = gson.fromJson(city, location);
                assertEquals(decoded.getClass().getSimpleName(), "City");
                assertEquals(gson.toJson(decoded, location), city);
                expectThrows(JsonParseException.class, () -> gson.fromJson("{}", location));
                expectThrows(JsonParseException.class, () -> gson.fromJson("[]", location));
            } else {
                party = mapper.readValue(PARTY, partyType);
                json = mapper.writeValueAsString(party);
                if (deduction) {
                    assertEquals(mapper.readValue(city, location).getClass().getSimpleName(), "City");
                }
            }
            List<?> contacts = (List<?>) partyType.getMethod("getPartyContacts").invoke(party);
            assertThat(contacts).extracting(c -> c.getClass().getSimpleName()).containsExactly("Email", "Phone", "PostalAddress");
            assertEquals(mapper.readTree(json), mapper.readTree(PARTY));
        }
    }

    @Test(dataProvider = "libraries")
    public void wrappersWhenDisabled(String library) {
        Path models = generate(library, Map.of("useOneOfInterfaces", false)).resolve("model");
        assertThat(models.resolve("Contact.java")).content().contains("class Contact extends AbstractOpenApiSchema");
        assertThat(models.resolve("Location.java")).content().contains("class Location extends AbstractOpenApiSchema");
        assertThat(models.resolve("Email.java")).content().doesNotContain("implements Contact");
    }

    // Compile the actual models with the test classpath and just the invoker methods they need.
    private URLClassLoader compileModels(Path client) throws Exception {
        Path classes = newTempFolder();
        List<String> options = new ArrayList<>(List.of("-proc:none", "-classpath", System.getProperty("java.class.path"),
                "-d", classes.toString()));
        options.add(Files.writeString(classes.resolve("JSON.java"), "package org.openapitools.client; public class JSON {"
                + "public static com.google.gson.Gson getGson() { return new com.google.gson.Gson(); } }").toString());
        options.add(Files.writeString(classes.resolve("ApiClient.java"), "package org.openapitools.client; public class ApiClient {"
                + "public static String urlEncode(String s) { return s; }"
                + "public static String valueToString(Object o) { return o.toString(); } }").toString());
        for (String name : MODELS) {
            String source = Files.readString(client.resolve("model/" + name + ".java"))
                    .replaceAll("@(?:javax|jakarta)\\.annotation\\.(?:Generated\\([^\\n]*\\)|Nullable|Nonnull)", "");
            options.add(Files.writeString(classes.resolve(name + ".java"), source).toString());
        }
        ByteArrayOutputStream diagnostics = new ByteArrayOutputStream();
        int result = ToolProvider.getSystemJavaCompiler().run(null, diagnostics, diagnostics, options.toArray(new String[0]));
        assertEquals(result, 0, diagnostics.toString(StandardCharsets.UTF_8));
        return new URLClassLoader(new URL[]{classes.toUri().toURL()}, getClass().getClassLoader());
    }
}
