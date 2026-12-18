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
import org.openapitools.model.AdditionalPropertiesBoolean;
import org.openapitools.model.AdditionalPropertiesInteger;
import org.openapitools.model.AdditionalPropertiesNumber;
import org.openapitools.model.AdditionalPropertiesString;
import org.springframework.lang.Nullable;

/**
 * AdditionalPropertiesClassRef
 */

@Generated(value = "org.openapitools.codegen.languages.SpringCodegen", comments = "Generator version: 7.29.0-SNAPSHOT")
public class AdditionalPropertiesClassRef {

  private @Nullable AdditionalPropertiesString mapString;

  private @Nullable AdditionalPropertiesNumber mapNumber;

  private @Nullable AdditionalPropertiesInteger mapInteger;

  private @Nullable AdditionalPropertiesBoolean mapBoolean;

  private @Nullable Object anytype1;

  public AdditionalPropertiesClassRef mapString(@Nullable AdditionalPropertiesString mapString) {
    this.mapString = mapString;
    return this;
  }

  /**
   * Get mapString
   * @return mapString
   */
  @Valid 
  @Schema(name = "map_string", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("map_string")
  public @Nullable AdditionalPropertiesString getMapString() {
    return mapString;
  }

  @JsonProperty("map_string")
  public void setMapString(@Nullable AdditionalPropertiesString mapString) {
    this.mapString = mapString;
  }

  public AdditionalPropertiesClassRef mapNumber(@Nullable AdditionalPropertiesNumber mapNumber) {
    this.mapNumber = mapNumber;
    return this;
  }

  /**
   * Get mapNumber
   * @return mapNumber
   */
  @Valid 
  @Schema(name = "map_number", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("map_number")
  public @Nullable AdditionalPropertiesNumber getMapNumber() {
    return mapNumber;
  }

  @JsonProperty("map_number")
  public void setMapNumber(@Nullable AdditionalPropertiesNumber mapNumber) {
    this.mapNumber = mapNumber;
  }

  public AdditionalPropertiesClassRef mapInteger(@Nullable AdditionalPropertiesInteger mapInteger) {
    this.mapInteger = mapInteger;
    return this;
  }

  /**
   * Get mapInteger
   * @return mapInteger
   */
  @Valid 
  @Schema(name = "map_integer", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("map_integer")
  public @Nullable AdditionalPropertiesInteger getMapInteger() {
    return mapInteger;
  }

  @JsonProperty("map_integer")
  public void setMapInteger(@Nullable AdditionalPropertiesInteger mapInteger) {
    this.mapInteger = mapInteger;
  }

  public AdditionalPropertiesClassRef mapBoolean(@Nullable AdditionalPropertiesBoolean mapBoolean) {
    this.mapBoolean = mapBoolean;
    return this;
  }

  /**
   * Get mapBoolean
   * @return mapBoolean
   */
  @Valid 
  @Schema(name = "map_boolean", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("map_boolean")
  public @Nullable AdditionalPropertiesBoolean getMapBoolean() {
    return mapBoolean;
  }

  @JsonProperty("map_boolean")
  public void setMapBoolean(@Nullable AdditionalPropertiesBoolean mapBoolean) {
    this.mapBoolean = mapBoolean;
  }

  public AdditionalPropertiesClassRef anytype1(@Nullable Object anytype1) {
    this.anytype1 = anytype1;
    return this;
  }

  /**
   * Get anytype1
   * @return anytype1
   */
  
  @Schema(name = "anytype_1", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("anytype_1")
  public @Nullable Object getAnytype1() {
    return anytype1;
  }

  @JsonProperty("anytype_1")
  public void setAnytype1(@Nullable Object anytype1) {
    this.anytype1 = anytype1;
  }

  @Override
  public boolean equals(Object o) {
    if (this == o) {
      return true;
    }
    if (o == null || getClass() != o.getClass()) {
      return false;
    }
    AdditionalPropertiesClassRef additionalPropertiesClassRef = (AdditionalPropertiesClassRef) o;
    return Objects.equals(this.mapString, additionalPropertiesClassRef.mapString) &&
        Objects.equals(this.mapNumber, additionalPropertiesClassRef.mapNumber) &&
        Objects.equals(this.mapInteger, additionalPropertiesClassRef.mapInteger) &&
        Objects.equals(this.mapBoolean, additionalPropertiesClassRef.mapBoolean) &&
        Objects.equals(this.anytype1, additionalPropertiesClassRef.anytype1);
  }

  @Override
  public int hashCode() {
    return Objects.hash(mapString, mapNumber, mapInteger, mapBoolean, anytype1);
  }

  @Override
  public String toString() {
    StringBuilder sb = new StringBuilder();
    sb.append("class AdditionalPropertiesClassRef {\n");
    sb.append("    mapString: ").append(toIndentedString(mapString)).append("\n");
    sb.append("    mapNumber: ").append(toIndentedString(mapNumber)).append("\n");
    sb.append("    mapInteger: ").append(toIndentedString(mapInteger)).append("\n");
    sb.append("    mapBoolean: ").append(toIndentedString(mapBoolean)).append("\n");
    sb.append("    anytype1: ").append(toIndentedString(anytype1)).append("\n");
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

