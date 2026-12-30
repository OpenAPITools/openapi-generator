package org.openapitools.model;

import com.fasterxml.jackson.annotation.JsonCreator;
import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.annotation.JsonProperty;
import com.fasterxml.jackson.annotation.JsonTypeName;
import com.fasterxml.jackson.annotation.JsonValue;
import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.annotation.Generated;
import jakarta.validation.Valid;
import jakarta.validation.constraints.*;
import java.net.URI;
import java.time.OffsetDateTime;
import java.util.*;
import java.util.Objects;
import org.openapitools.model.OuterEnumIntegerDto;
import org.springframework.lang.Nullable;

/**
 * OuterObjectWithEnumPropertyDto
 */

@JsonTypeName("OuterObjectWithEnumProperty")
@Generated(value = "org.openapitools.codegen.languages.SpringCodegen", comments = "Generator version: 7.30.0-SNAPSHOT")
public class OuterObjectWithEnumPropertyDto {

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private OuterEnumIntegerDto value;

  public OuterObjectWithEnumPropertyDto() {
    super();
  }

  /**
   * Constructor with only required parameters
   */
  public OuterObjectWithEnumPropertyDto(OuterEnumIntegerDto value) {
    this.value = value;
  }

  public OuterObjectWithEnumPropertyDto value(OuterEnumIntegerDto value) {
    this.value = value;
    return this;
  }

  /**
   * Get value
   * @return value
   */
  @NotNull @Valid 
  @Schema(name = "value", requiredMode = Schema.RequiredMode.REQUIRED, enumAsRef = true)
  @JsonProperty("value")
  public OuterEnumIntegerDto getValue() {
    return value;
  }

  @JsonProperty("value")
  public void setValue(OuterEnumIntegerDto value) {
    this.value = value;
  }

  @Override
  public boolean equals(Object o) {
    if (this == o) {
      return true;
    }
    if (o == null || getClass() != o.getClass()) {
      return false;
    }
    OuterObjectWithEnumPropertyDto outerObjectWithEnumProperty = (OuterObjectWithEnumPropertyDto) o;
    return Objects.equals(this.value, outerObjectWithEnumProperty.value);
  }

  @Override
  public int hashCode() {
    return Objects.hash(value);
  }

  @Override
  public String toString() {
    StringBuilder sb = new StringBuilder();
    sb.append("class OuterObjectWithEnumPropertyDto {\n");
    sb.append("    value: ").append(toIndentedString(value)).append("\n");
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

