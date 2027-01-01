package org.openapitools.model;

import com.fasterxml.jackson.annotation.JsonAnyGetter;
import com.fasterxml.jackson.annotation.JsonAnySetter;
import com.fasterxml.jackson.annotation.JsonCreator;
import com.fasterxml.jackson.annotation.JsonProperty;
import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.annotation.Generated;
import jakarta.validation.Valid;
import jakarta.validation.constraints.*;
import java.net.URI;
import java.time.OffsetDateTime;
import java.util.*;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;
import org.springframework.lang.Nullable;

/**
 * Item
 *
 * @param value Get value
 * @param additionalProperties the additional (undeclared) properties, by name
 */

@Generated(value = "org.openapitools.codegen.languages.SpringCodegen", comments = "Generator version: 7.30.0-SNAPSHOT")
public record Item(
    
    @Schema(name = "value", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
    @JsonProperty("value")
    @Nullable String value,

    @JsonAnySetter
    @JsonAnyGetter
    Map<String, Object> additionalProperties
) {

  public Item {
    if (additionalProperties == null) {
      additionalProperties = new LinkedHashMap<>();
    }
  }

  /**
   * Return the additional (undeclared) property with the specified name.
   */
  public Object getAdditionalProperty(String key) {
    return additionalProperties.get(key);
  }

  /**
   * Builder of Item. Components that are not set get their initial value from the constructor.
   * The builder can be used again after {@link #build()}.
   */
  public static class Builder {

    private String value;

    private Map<String, Object> additionalProperties;

    public Builder() {
    }

    protected Builder copyOf(Item value) {
      this.value = value.value();
      this.additionalProperties = value.additionalProperties() == null ? null : new LinkedHashMap<>(value.additionalProperties());
      return this;
    }

    public Item.Builder value(String value) {
      this.value = value;
      return this;
    }

    public Item.Builder additionalProperties(Map<String, Object> additionalProperties) {
      this.additionalProperties = additionalProperties;
      return this;
    }

    /**
     * Returns a new Item from the values set so far; the builder stays usable.
     */
    public Item build() {
      return new Item(this.value, this.additionalProperties);
    }
  }

  /**
   * Create a builder with no initialized component (the constructor applies the initial values).
   */
  public static Item.Builder builder() {
    return new Item.Builder();
  }

  /**
   * Create a builder holding every component of this record.
   */
  public Item.Builder toBuilder() {
    return new Item.Builder().copyOf(this);
  }

}

