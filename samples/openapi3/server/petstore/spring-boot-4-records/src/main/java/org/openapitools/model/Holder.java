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
import org.openapitools.model.Loose;
import org.openapitools.model.Tagged;
import org.springframework.lang.Nullable;

/**
 * Holder
 *
 * @param tagged Get tagged
 * @param loose Get loose
 * @param additionalProperties the additional (undeclared) properties, by name
 */

@Generated(value = "org.openapitools.codegen.languages.SpringCodegen", comments = "Generator version: 7.30.0-SNAPSHOT")
public record Holder(
    @Valid 
    @Schema(name = "tagged", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
    @JsonProperty("tagged")
    @Nullable Tagged tagged,

    @Valid 
    @Schema(name = "loose", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
    @JsonProperty("loose")
    @Nullable Loose loose,

    @JsonAnySetter
    @JsonAnyGetter
    Map<String, Object> additionalProperties
) {

  public Holder {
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
   * Builder of Holder. Components that are not set get their initial value from the constructor.
   * The builder can be used again after {@link #build()}.
   */
  public static class Builder {

    private Tagged tagged;

    private Loose loose;

    private Map<String, Object> additionalProperties;

    public Builder() {
    }

    protected Builder copyOf(Holder value) {
      this.tagged = value.tagged();
      this.loose = value.loose();
      this.additionalProperties = value.additionalProperties() == null ? null : new LinkedHashMap<>(value.additionalProperties());
      return this;
    }

    public Holder.Builder tagged(Tagged tagged) {
      this.tagged = tagged;
      return this;
    }

    public Holder.Builder loose(Loose loose) {
      this.loose = loose;
      return this;
    }

    public Holder.Builder additionalProperties(Map<String, Object> additionalProperties) {
      this.additionalProperties = additionalProperties;
      return this;
    }

    /**
     * Returns a new Holder from the values set so far; the builder stays usable.
     */
    public Holder build() {
      return new Holder(this.tagged, this.loose, this.additionalProperties);
    }
  }

  /**
   * Create a builder with no initialized component (the constructor applies the initial values).
   */
  public static Holder.Builder builder() {
    return new Holder.Builder();
  }

  /**
   * Create a builder holding every component of this record.
   */
  public Holder.Builder toBuilder() {
    return new Holder.Builder().copyOf(this);
  }

}

