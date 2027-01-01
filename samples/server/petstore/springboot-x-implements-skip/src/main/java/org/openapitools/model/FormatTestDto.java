package org.openapitools.model;

import com.fasterxml.jackson.annotation.JsonCreator;
import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.annotation.JsonProperty;
import com.fasterxml.jackson.annotation.JsonTypeName;
import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.annotation.Generated;
import jakarta.validation.Valid;
import jakarta.validation.constraints.*;
import java.math.BigDecimal;
import java.net.URI;
import java.time.LocalDate;
import java.time.OffsetDateTime;
import java.util.*;
import java.util.Arrays;
import java.util.Objects;
import java.util.UUID;
import org.springframework.format.annotation.DateTimeFormat;
import org.springframework.lang.Nullable;

/**
 * FormatTestDto
 */

@JsonTypeName("format_test")
@Generated(value = "org.openapitools.codegen.languages.SpringCodegen", comments = "Generator version: 7.30.0-SNAPSHOT")
public class FormatTestDto {

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable Integer integer;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable Integer int32;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable Long int64;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private BigDecimal number;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable Float _float;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable Double _double;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable BigDecimal decimal;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable String string;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private byte[] _byte;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable org.springframework.core.io.Resource binary;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  @DateTimeFormat(iso = DateTimeFormat.ISO.DATE)
  private LocalDate date;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  @DateTimeFormat(iso = DateTimeFormat.ISO.DATE_TIME)
  private @Nullable OffsetDateTime dateTime;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable UUID uuid;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private String password;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable String patternWithDigits;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable String patternWithDigitsAndDelimiter;

  public FormatTestDto() {
    super();
  }

  /**
   * Constructor with only required parameters
   */
  public FormatTestDto(BigDecimal number, byte[] _byte, LocalDate date, String password) {
    this.number = number;
    this._byte = _byte;
    this.date = date;
    this.password = password;
  }

  public FormatTestDto integer(@Nullable Integer integer) {
    this.integer = integer;
    return this;
  }

  /**
   * Get integer
   * minimum: 10
   * maximum: 100
   * @return integer
   */
  @Min(value = 10) @Max(value = 100) 
  @Schema(name = "integer", requiredMode = Schema.RequiredMode.NOT_REQUIRED, minimum = "10", maximum = "100")
  @JsonProperty("integer")
  public @Nullable Integer getInteger() {
    return integer;
  }

  @JsonProperty("integer")
  public void setInteger(@Nullable Integer integer) {
    this.integer = integer;
  }

  public FormatTestDto int32(@Nullable Integer int32) {
    this.int32 = int32;
    return this;
  }

  /**
   * Get int32
   * minimum: 20
   * maximum: 200
   * @return int32
   */
  @Min(value = 20) @Max(value = 200) 
  @Schema(name = "int32", requiredMode = Schema.RequiredMode.NOT_REQUIRED, minimum = "20", maximum = "200")
  @JsonProperty("int32")
  public @Nullable Integer getInt32() {
    return int32;
  }

  @JsonProperty("int32")
  public void setInt32(@Nullable Integer int32) {
    this.int32 = int32;
  }

  public FormatTestDto int64(@Nullable Long int64) {
    this.int64 = int64;
    return this;
  }

  /**
   * Get int64
   * @return int64
   */
  
  @Schema(name = "int64", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("int64")
  public @Nullable Long getInt64() {
    return int64;
  }

  @JsonProperty("int64")
  public void setInt64(@Nullable Long int64) {
    this.int64 = int64;
  }

  public FormatTestDto number(BigDecimal number) {
    this.number = number;
    return this;
  }

  /**
   * Get number
   * minimum: 32.1
   * maximum: 543.2
   * @return number
   */
  @NotNull @Valid @DecimalMin(value = "32.1") @DecimalMax(value = "543.2") 
  @Schema(name = "number", requiredMode = Schema.RequiredMode.REQUIRED, minimum = "32.1", maximum = "543.2")
  @JsonProperty("number")
  public BigDecimal getNumber() {
    return number;
  }

  @JsonProperty("number")
  public void setNumber(BigDecimal number) {
    this.number = number;
  }

  public FormatTestDto _float(@Nullable Float _float) {
    this._float = _float;
    return this;
  }

  /**
   * Get _float
   * minimum: 54.3
   * maximum: 987.6
   * @return _float
   */
  @DecimalMin(value = "54.3") @DecimalMax(value = "987.6") 
  @Schema(name = "float", requiredMode = Schema.RequiredMode.NOT_REQUIRED, minimum = "54.3", maximum = "987.6")
  @JsonProperty("float")
  public @Nullable Float getFloat() {
    return _float;
  }

  @JsonProperty("float")
  public void setFloat(@Nullable Float _float) {
    this._float = _float;
  }

  public FormatTestDto _double(@Nullable Double _double) {
    this._double = _double;
    return this;
  }

  /**
   * Get _double
   * minimum: 67.8
   * maximum: 123.4
   * @return _double
   */
  @DecimalMin(value = "67.8") @DecimalMax(value = "123.4") 
  @Schema(name = "double", requiredMode = Schema.RequiredMode.NOT_REQUIRED, minimum = "67.8", maximum = "123.4")
  @JsonProperty("double")
  public @Nullable Double getDouble() {
    return _double;
  }

  @JsonProperty("double")
  public void setDouble(@Nullable Double _double) {
    this._double = _double;
  }

  public FormatTestDto decimal(@Nullable BigDecimal decimal) {
    this.decimal = decimal;
    return this;
  }

  /**
   * Get decimal
   * @return decimal
   */
  @Valid 
  @Schema(name = "decimal", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("decimal")
  public @Nullable BigDecimal getDecimal() {
    return decimal;
  }

  @JsonProperty("decimal")
  public void setDecimal(@Nullable BigDecimal decimal) {
    this.decimal = decimal;
  }

  public FormatTestDto string(@Nullable String string) {
    this.string = string;
    return this;
  }

  /**
   * Get string
   * @return string
   */
  @Pattern(regexp = "/[a-z]/i") 
  @Schema(name = "string", requiredMode = Schema.RequiredMode.NOT_REQUIRED, pattern = "/[a-z]/i")
  @JsonProperty("string")
  public @Nullable String getString() {
    return string;
  }

  @JsonProperty("string")
  public void setString(@Nullable String string) {
    this.string = string;
  }

  public FormatTestDto _byte(byte[] _byte) {
    this._byte = _byte;
    return this;
  }

  /**
   * Get _byte
   * @return _byte
   */
  @NotNull 
  @Schema(name = "byte", requiredMode = Schema.RequiredMode.REQUIRED)
  @JsonProperty("byte")
  public byte[] getByte() {
    return _byte;
  }

  @JsonProperty("byte")
  public void setByte(byte[] _byte) {
    this._byte = _byte;
  }

  public FormatTestDto binary(@Nullable org.springframework.core.io.Resource binary) {
    this.binary = binary;
    return this;
  }

  /**
   * Get binary
   * @return binary
   */
  @Valid 
  @Schema(name = "binary", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("binary")
  public @Nullable org.springframework.core.io.Resource getBinary() {
    return binary;
  }

  @JsonProperty("binary")
  public void setBinary(@Nullable org.springframework.core.io.Resource binary) {
    this.binary = binary;
  }

  public FormatTestDto date(LocalDate date) {
    this.date = date;
    return this;
  }

  /**
   * Get date
   * @return date
   */
  @NotNull @Valid 
  @Schema(name = "date", requiredMode = Schema.RequiredMode.REQUIRED)
  @JsonProperty("date")
  public LocalDate getDate() {
    return date;
  }

  @JsonProperty("date")
  public void setDate(LocalDate date) {
    this.date = date;
  }

  public FormatTestDto dateTime(@Nullable OffsetDateTime dateTime) {
    this.dateTime = dateTime;
    return this;
  }

  /**
   * Get dateTime
   * @return dateTime
   */
  @Valid 
  @Schema(name = "dateTime", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("dateTime")
  public @Nullable OffsetDateTime getDateTime() {
    return dateTime;
  }

  @JsonProperty("dateTime")
  public void setDateTime(@Nullable OffsetDateTime dateTime) {
    this.dateTime = dateTime;
  }

  public FormatTestDto uuid(@Nullable UUID uuid) {
    this.uuid = uuid;
    return this;
  }

  /**
   * Get uuid
   * @return uuid
   */
  @Valid 
  @Schema(name = "uuid", example = "72f98069-206d-4f12-9f12-3d1e525a8e84", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("uuid")
  public @Nullable UUID getUuid() {
    return uuid;
  }

  @JsonProperty("uuid")
  public void setUuid(@Nullable UUID uuid) {
    this.uuid = uuid;
  }

  public FormatTestDto password(String password) {
    this.password = password;
    return this;
  }

  /**
   * Get password
   * @return password
   */
  @NotNull @Size(min = 10, max = 64) 
  @Schema(name = "password", requiredMode = Schema.RequiredMode.REQUIRED, maxLength = 64, minLength = 10)
  @JsonProperty("password")
  public String getPassword() {
    return password;
  }

  @JsonProperty("password")
  public void setPassword(String password) {
    this.password = password;
  }

  public FormatTestDto patternWithDigits(@Nullable String patternWithDigits) {
    this.patternWithDigits = patternWithDigits;
    return this;
  }

  /**
   * A string that is a 10 digit number. Can have leading zeros.
   * @return patternWithDigits
   */
  @Pattern(regexp = "^\\d{10}$") 
  @Schema(name = "pattern_with_digits", description = "A string that is a 10 digit number. Can have leading zeros.", requiredMode = Schema.RequiredMode.NOT_REQUIRED, pattern = "^\\d{10}$")
  @JsonProperty("pattern_with_digits")
  public @Nullable String getPatternWithDigits() {
    return patternWithDigits;
  }

  @JsonProperty("pattern_with_digits")
  public void setPatternWithDigits(@Nullable String patternWithDigits) {
    this.patternWithDigits = patternWithDigits;
  }

  public FormatTestDto patternWithDigitsAndDelimiter(@Nullable String patternWithDigitsAndDelimiter) {
    this.patternWithDigitsAndDelimiter = patternWithDigitsAndDelimiter;
    return this;
  }

  /**
   * A string starting with 'image_' (case insensitive) and one to three digits following i.e. Image_01.
   * @return patternWithDigitsAndDelimiter
   */
  @Pattern(regexp = "/^image_\\d{1,3}$/i") 
  @Schema(name = "pattern_with_digits_and_delimiter", description = "A string starting with 'image_' (case insensitive) and one to three digits following i.e. Image_01.", requiredMode = Schema.RequiredMode.NOT_REQUIRED, pattern = "/^image_\\d{1,3}$/i")
  @JsonProperty("pattern_with_digits_and_delimiter")
  public @Nullable String getPatternWithDigitsAndDelimiter() {
    return patternWithDigitsAndDelimiter;
  }

  @JsonProperty("pattern_with_digits_and_delimiter")
  public void setPatternWithDigitsAndDelimiter(@Nullable String patternWithDigitsAndDelimiter) {
    this.patternWithDigitsAndDelimiter = patternWithDigitsAndDelimiter;
  }

  @Override
  public boolean equals(Object o) {
    if (this == o) {
      return true;
    }
    if (o == null || getClass() != o.getClass()) {
      return false;
    }
    FormatTestDto formatTest = (FormatTestDto) o;
    return Objects.equals(this.integer, formatTest.integer) &&
        Objects.equals(this.int32, formatTest.int32) &&
        Objects.equals(this.int64, formatTest.int64) &&
        Objects.equals(this.number, formatTest.number) &&
        Objects.equals(this._float, formatTest._float) &&
        Objects.equals(this._double, formatTest._double) &&
        Objects.equals(this.decimal, formatTest.decimal) &&
        Objects.equals(this.string, formatTest.string) &&
        Arrays.equals(this._byte, formatTest._byte) &&
        Objects.equals(this.binary, formatTest.binary) &&
        Objects.equals(this.date, formatTest.date) &&
        Objects.equals(this.dateTime, formatTest.dateTime) &&
        Objects.equals(this.uuid, formatTest.uuid) &&
        Objects.equals(this.password, formatTest.password) &&
        Objects.equals(this.patternWithDigits, formatTest.patternWithDigits) &&
        Objects.equals(this.patternWithDigitsAndDelimiter, formatTest.patternWithDigitsAndDelimiter);
  }

  @Override
  public int hashCode() {
    return Objects.hash(integer, int32, int64, number, _float, _double, decimal, string, Arrays.hashCode(_byte), binary, date, dateTime, uuid, password, patternWithDigits, patternWithDigitsAndDelimiter);
  }

  @Override
  public String toString() {
    StringBuilder sb = new StringBuilder();
    sb.append("class FormatTestDto {\n");
    sb.append("    integer: ").append(toIndentedString(integer)).append("\n");
    sb.append("    int32: ").append(toIndentedString(int32)).append("\n");
    sb.append("    int64: ").append(toIndentedString(int64)).append("\n");
    sb.append("    number: ").append(toIndentedString(number)).append("\n");
    sb.append("    _float: ").append(toIndentedString(_float)).append("\n");
    sb.append("    _double: ").append(toIndentedString(_double)).append("\n");
    sb.append("    decimal: ").append(toIndentedString(decimal)).append("\n");
    sb.append("    string: ").append(toIndentedString(string)).append("\n");
    sb.append("    _byte: ").append(toIndentedString(_byte)).append("\n");
    sb.append("    binary: ").append(toIndentedString(binary)).append("\n");
    sb.append("    date: ").append(toIndentedString(date)).append("\n");
    sb.append("    dateTime: ").append(toIndentedString(dateTime)).append("\n");
    sb.append("    uuid: ").append(toIndentedString(uuid)).append("\n");
    sb.append("    password: ").append("*").append("\n");
    sb.append("    patternWithDigits: ").append(toIndentedString(patternWithDigits)).append("\n");
    sb.append("    patternWithDigitsAndDelimiter: ").append(toIndentedString(patternWithDigitsAndDelimiter)).append("\n");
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

