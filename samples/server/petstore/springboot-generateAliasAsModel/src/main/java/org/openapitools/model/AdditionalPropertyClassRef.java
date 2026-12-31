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
import org.openapitools.model.AdditionalPropertyArrayAnyType;
import org.openapitools.model.AdditionalPropertyArrayInteger;
import org.openapitools.model.AdditionalPropertyBoolean;
import org.openapitools.model.AdditionalPropertyInteger;
import org.openapitools.model.AdditionalPropertyMapAnyType;
import org.openapitools.model.AdditionalPropertyMapString;
import org.openapitools.model.AdditionalPropertyNumber;
import org.openapitools.model.AdditionalPropertyString;
import org.springframework.lang.Nullable;

/**
 * AdditionalPropertyClassRef
 */

@Generated(value = "org.openapitools.codegen.languages.SpringCodegen", comments = "Generator version: 7.29.0-SNAPSHOT")
public class AdditionalPropertyClassRef {

  private @Nullable AdditionalPropertyString mapString;

  private @Nullable AdditionalPropertyNumber mapNumber;

  private @Nullable AdditionalPropertyInteger mapInteger;

  private @Nullable AdditionalPropertyBoolean mapBoolean;

  private @Nullable AdditionalPropertyArrayInteger mapArrayInteger;

  private @Nullable AdditionalPropertyArrayAnyType mapArrayAnytype;

  private @Nullable AdditionalPropertyMapString mapMapString;

  private @Nullable AdditionalPropertyMapAnyType mapMapAnytype;

  private @Nullable Object anytype1;

  public AdditionalPropertyClassRef mapString(@Nullable AdditionalPropertyString mapString) {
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
  public @Nullable AdditionalPropertyString getMapString() {
    return mapString;
  }

  @JsonProperty("map_string")
  public void setMapString(@Nullable AdditionalPropertyString mapString) {
    this.mapString = mapString;
  }

  public AdditionalPropertyClassRef mapNumber(@Nullable AdditionalPropertyNumber mapNumber) {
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
  public @Nullable AdditionalPropertyNumber getMapNumber() {
    return mapNumber;
  }

  @JsonProperty("map_number")
  public void setMapNumber(@Nullable AdditionalPropertyNumber mapNumber) {
    this.mapNumber = mapNumber;
  }

  public AdditionalPropertyClassRef mapInteger(@Nullable AdditionalPropertyInteger mapInteger) {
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
  public @Nullable AdditionalPropertyInteger getMapInteger() {
    return mapInteger;
  }

  @JsonProperty("map_integer")
  public void setMapInteger(@Nullable AdditionalPropertyInteger mapInteger) {
    this.mapInteger = mapInteger;
  }

  public AdditionalPropertyClassRef mapBoolean(@Nullable AdditionalPropertyBoolean mapBoolean) {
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
  public @Nullable AdditionalPropertyBoolean getMapBoolean() {
    return mapBoolean;
  }

  @JsonProperty("map_boolean")
  public void setMapBoolean(@Nullable AdditionalPropertyBoolean mapBoolean) {
    this.mapBoolean = mapBoolean;
  }

  public AdditionalPropertyClassRef mapArrayInteger(@Nullable AdditionalPropertyArrayInteger mapArrayInteger) {
    this.mapArrayInteger = mapArrayInteger;
    return this;
  }

  /**
   * Get mapArrayInteger
   * @return mapArrayInteger
   */
  @Valid 
  @Schema(name = "map_array_integer", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("map_array_integer")
  public @Nullable AdditionalPropertyArrayInteger getMapArrayInteger() {
    return mapArrayInteger;
  }

  @JsonProperty("map_array_integer")
  public void setMapArrayInteger(@Nullable AdditionalPropertyArrayInteger mapArrayInteger) {
    this.mapArrayInteger = mapArrayInteger;
  }

  public AdditionalPropertyClassRef mapArrayAnytype(@Nullable AdditionalPropertyArrayAnyType mapArrayAnytype) {
    this.mapArrayAnytype = mapArrayAnytype;
    return this;
  }

  /**
   * Get mapArrayAnytype
   * @return mapArrayAnytype
   */
  @Valid 
  @Schema(name = "map_array_anytype", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("map_array_anytype")
  public @Nullable AdditionalPropertyArrayAnyType getMapArrayAnytype() {
    return mapArrayAnytype;
  }

  @JsonProperty("map_array_anytype")
  public void setMapArrayAnytype(@Nullable AdditionalPropertyArrayAnyType mapArrayAnytype) {
    this.mapArrayAnytype = mapArrayAnytype;
  }

  public AdditionalPropertyClassRef mapMapString(@Nullable AdditionalPropertyMapString mapMapString) {
    this.mapMapString = mapMapString;
    return this;
  }

  /**
   * Get mapMapString
   * @return mapMapString
   */
  @Valid 
  @Schema(name = "map_map_string", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("map_map_string")
  public @Nullable AdditionalPropertyMapString getMapMapString() {
    return mapMapString;
  }

  @JsonProperty("map_map_string")
  public void setMapMapString(@Nullable AdditionalPropertyMapString mapMapString) {
    this.mapMapString = mapMapString;
  }

  public AdditionalPropertyClassRef mapMapAnytype(@Nullable AdditionalPropertyMapAnyType mapMapAnytype) {
    this.mapMapAnytype = mapMapAnytype;
    return this;
  }

  /**
   * Get mapMapAnytype
   * @return mapMapAnytype
   */
  @Valid 
  @Schema(name = "map_map_anytype", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("map_map_anytype")
  public @Nullable AdditionalPropertyMapAnyType getMapMapAnytype() {
    return mapMapAnytype;
  }

  @JsonProperty("map_map_anytype")
  public void setMapMapAnytype(@Nullable AdditionalPropertyMapAnyType mapMapAnytype) {
    this.mapMapAnytype = mapMapAnytype;
  }

  public AdditionalPropertyClassRef anytype1(@Nullable Object anytype1) {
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
    AdditionalPropertyClassRef additionalPropertyClassRef = (AdditionalPropertyClassRef) o;
    return Objects.equals(this.mapString, additionalPropertyClassRef.mapString) &&
        Objects.equals(this.mapNumber, additionalPropertyClassRef.mapNumber) &&
        Objects.equals(this.mapInteger, additionalPropertyClassRef.mapInteger) &&
        Objects.equals(this.mapBoolean, additionalPropertyClassRef.mapBoolean) &&
        Objects.equals(this.mapArrayInteger, additionalPropertyClassRef.mapArrayInteger) &&
        Objects.equals(this.mapArrayAnytype, additionalPropertyClassRef.mapArrayAnytype) &&
        Objects.equals(this.mapMapString, additionalPropertyClassRef.mapMapString) &&
        Objects.equals(this.mapMapAnytype, additionalPropertyClassRef.mapMapAnytype) &&
        Objects.equals(this.anytype1, additionalPropertyClassRef.anytype1);
  }

  @Override
  public int hashCode() {
    return Objects.hash(mapString, mapNumber, mapInteger, mapBoolean, mapArrayInteger, mapArrayAnytype, mapMapString, mapMapAnytype, anytype1);
  }

  @Override
  public String toString() {
    StringBuilder sb = new StringBuilder();
    sb.append("class AdditionalPropertyClassRef {\n");
    sb.append("    mapString: ").append(toIndentedString(mapString)).append("\n");
    sb.append("    mapNumber: ").append(toIndentedString(mapNumber)).append("\n");
    sb.append("    mapInteger: ").append(toIndentedString(mapInteger)).append("\n");
    sb.append("    mapBoolean: ").append(toIndentedString(mapBoolean)).append("\n");
    sb.append("    mapArrayInteger: ").append(toIndentedString(mapArrayInteger)).append("\n");
    sb.append("    mapArrayAnytype: ").append(toIndentedString(mapArrayAnytype)).append("\n");
    sb.append("    mapMapString: ").append(toIndentedString(mapMapString)).append("\n");
    sb.append("    mapMapAnytype: ").append(toIndentedString(mapMapAnytype)).append("\n");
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

