package org.openapitools.model;

import com.fasterxml.jackson.annotation.JsonCreator;
import com.fasterxml.jackson.annotation.JsonProperty;
import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.annotation.Generated;
import jakarta.validation.Valid;
import jakarta.validation.constraints.*;
import java.net.URI;
import java.time.OffsetDateTime;
import java.util.*;
import java.util.Objects;
import org.openapitools.model.AdditionalPropertiesClass;
import org.openapitools.model.AdditionalPropertiesClassRef;
import org.openapitools.model.MixedPropertiesAndAdditionalPropertiesClass;
import org.springframework.lang.Nullable;

/**
 * AdditionalProperties
 */

@Generated(value = "org.openapitools.codegen.languages.SpringCodegen", comments = "Generator version: 7.29.0-SNAPSHOT")
public class AdditionalProperties {

  private @Nullable AdditionalPropertiesClassRef additionalPropertiesClassRef;

  private @Nullable AdditionalPropertiesClass additionalPropertiesClass;

  private @Nullable MixedPropertiesAndAdditionalPropertiesClass mixed;

  public AdditionalProperties additionalPropertiesClassRef(@Nullable AdditionalPropertiesClassRef additionalPropertiesClassRef) {
    this.additionalPropertiesClassRef = additionalPropertiesClassRef;
    return this;
  }

  /**
   * Get additionalPropertiesClassRef
   * @return additionalPropertiesClassRef
   */
  @Valid 
  @Schema(name = "additionalPropertiesClassRef", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("additionalPropertiesClassRef")
  public @Nullable AdditionalPropertiesClassRef getAdditionalPropertiesClassRef() {
    return additionalPropertiesClassRef;
  }

  @JsonProperty("additionalPropertiesClassRef")
  public void setAdditionalPropertiesClassRef(@Nullable AdditionalPropertiesClassRef additionalPropertiesClassRef) {
    this.additionalPropertiesClassRef = additionalPropertiesClassRef;
  }

  public AdditionalProperties additionalPropertiesClass(@Nullable AdditionalPropertiesClass additionalPropertiesClass) {
    this.additionalPropertiesClass = additionalPropertiesClass;
    return this;
  }

  /**
   * Get additionalPropertiesClass
   * @return additionalPropertiesClass
   */
  @Valid 
  @Schema(name = "additionalPropertiesClass", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("additionalPropertiesClass")
  public @Nullable AdditionalPropertiesClass getAdditionalPropertiesClass() {
    return additionalPropertiesClass;
  }

  @JsonProperty("additionalPropertiesClass")
  public void setAdditionalPropertiesClass(@Nullable AdditionalPropertiesClass additionalPropertiesClass) {
    this.additionalPropertiesClass = additionalPropertiesClass;
  }

  public AdditionalProperties mixed(@Nullable MixedPropertiesAndAdditionalPropertiesClass mixed) {
    this.mixed = mixed;
    return this;
  }

  /**
   * Get mixed
   * @return mixed
   */
  @Valid 
  @Schema(name = "mixed", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("mixed")
  public @Nullable MixedPropertiesAndAdditionalPropertiesClass getMixed() {
    return mixed;
  }

  @JsonProperty("mixed")
  public void setMixed(@Nullable MixedPropertiesAndAdditionalPropertiesClass mixed) {
    this.mixed = mixed;
  }

  @Override
  public boolean equals(Object o) {
    if (this == o) {
      return true;
    }
    if (o == null || getClass() != o.getClass()) {
      return false;
    }
    AdditionalProperties additionalProperties = (AdditionalProperties) o;
    return Objects.equals(this.additionalPropertiesClassRef, additionalProperties.additionalPropertiesClassRef) &&
        Objects.equals(this.additionalPropertiesClass, additionalProperties.additionalPropertiesClass) &&
        Objects.equals(this.mixed, additionalProperties.mixed);
  }

  @Override
  public int hashCode() {
    return Objects.hash(additionalPropertiesClassRef, additionalPropertiesClass, mixed);
  }

  @Override
  public String toString() {
    StringBuilder sb = new StringBuilder();
    sb.append("class AdditionalProperties {\n");
    sb.append("    additionalPropertiesClassRef: ").append(toIndentedString(additionalPropertiesClassRef)).append("\n");
    sb.append("    additionalPropertiesClass: ").append(toIndentedString(additionalPropertiesClass)).append("\n");
    sb.append("    mixed: ").append(toIndentedString(mixed)).append("\n");
    sb.append("}");
    return sb.toString();
  }

  /**
   * Convert the given object to string with each line indented by 4 spaces
   * (except the first line).
   */
  private String toIndentedString(@Nullable Object o) {
    return o == null ? "null" : o.toString().replace("\n", "\n    ");
  }
}

