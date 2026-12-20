package org.openapitools.model;

import com.fasterxml.jackson.annotation.JsonCreator;
import com.fasterxml.jackson.annotation.JsonProperty;
import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.annotation.Generated;
import jakarta.validation.Valid;
import jakarta.validation.constraints.*;
import jakarta.xml.bind.annotation.*;
import java.math.BigDecimal;
import java.net.URI;
import java.time.OffsetDateTime;
import java.util.*;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.NoSuchElementException;
import java.util.Objects;
import org.jspecify.annotations.Nullable;
import org.openapitools.jackson.nullable.JsonNullable;
import org.springframework.format.annotation.DateTimeFormat;
import tools.jackson.dataformat.xml.annotation.JacksonXmlElementWrapper;
import tools.jackson.dataformat.xml.annotation.JacksonXmlProperty;
import tools.jackson.dataformat.xml.annotation.JacksonXmlRootElement;

/**
 * Foo
 */

@JacksonXmlRootElement(localName = "Foo")
@XmlRootElement(name = "Foo")
@XmlAccessorType(XmlAccessType.FIELD)
@Generated(value = "org.openapitools.codegen.languages.SpringCodegen", comments = "Generator version: 7.29.0-SNAPSHOT")
public class Foo {

  @DateTimeFormat(iso = DateTimeFormat.ISO.DATE_TIME)
  private JsonNullable<java.time.Instant> dt = JsonNullable.<java.time.Instant>undefined();

  @DateTimeFormat(iso = DateTimeFormat.ISO.DATE_TIME)
  private JsonNullable<java.time.@Nullable Instant> nullableDt = JsonNullable.<java.time.@Nullable Instant>undefined();

  private JsonNullable<org.springframework.core.io.Resource> binary = JsonNullable.<org.springframework.core.io.Resource>undefined();

  private JsonNullable<org.springframework.core.io.@Nullable Resource> nullableBinary = JsonNullable.<org.springframework.core.io.@Nullable Resource>undefined();

  private JsonNullable<List<java.time.Instant>> listOfDt = JsonNullable.<List<java.time.Instant>>undefined();

  private JsonNullable<List<java.time.Instant>> listMinIntems = JsonNullable.<List<java.time.Instant>>undefined();

  private JsonNullable<@Nullable List<java.time.Instant>> nullableListMinIntems = JsonNullable.<@Nullable List<java.time.Instant>>undefined();

  @DateTimeFormat(iso = DateTimeFormat.ISO.DATE_TIME)
  private java.time.Instant requiredDt;

  private JsonNullable<java.math.BigDecimal> number = JsonNullable.<java.math.BigDecimal>undefined();

  private JsonNullable<java.math.@Nullable BigDecimal> nullableNumber = JsonNullable.<java.math.@Nullable BigDecimal>undefined();

  private JsonNullable<String> color = JsonNullable.<String>undefined();

  private String requiredColor = "red";

  private JsonNullable<@Nullable String> nullableColor = JsonNullable.<@Nullable String>undefined();

  public Foo() {
    super();
  }

  /**
   * Constructor with only required parameters
   */
  public Foo(java.time.Instant requiredDt, String requiredColor) {
    this.requiredDt = requiredDt;
    this.requiredColor = requiredColor;
  }

  /**
   * Constructor with all args parameters
   */
  public Foo(java.time.@Nullable Instant dt, java.time.@Nullable Instant nullableDt, org.springframework.core.io.@Nullable Resource binary, org.springframework.core.io.@Nullable Resource nullableBinary, @Nullable List<java.time.Instant> listOfDt, @Nullable List<java.time.Instant> listMinIntems, @Nullable List<java.time.Instant> nullableListMinIntems, java.time.Instant requiredDt, java.math.@Nullable BigDecimal number, java.math.@Nullable BigDecimal nullableNumber, @Nullable String color, String requiredColor, @Nullable String nullableColor) {
      this.dt = JsonNullable.of(dt);
      this.nullableDt = JsonNullable.of(nullableDt);
      this.binary = JsonNullable.of(binary);
      this.nullableBinary = JsonNullable.of(nullableBinary);
      this.listOfDt = JsonNullable.of(listOfDt);
      this.listMinIntems = JsonNullable.of(listMinIntems);
      this.nullableListMinIntems = JsonNullable.of(nullableListMinIntems);
      this.requiredDt = requiredDt;
      this.number = JsonNullable.of(number);
      this.nullableNumber = JsonNullable.of(nullableNumber);
      this.color = JsonNullable.of(color);
      this.requiredColor = requiredColor;
      this.nullableColor = JsonNullable.of(nullableColor);
  }

  public Foo dt(java.time.@Nullable Instant dt) {
    this.dt = JsonNullable.of(dt);
    return this;
  }

  /**
   * Get dt
   * @return dt
   */
  @NotNull @Valid 
  @Schema(name = "dt", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("dt")
  @JacksonXmlProperty(localName = "dt")
  @XmlElement(name = "dt")
  public JsonNullable<java.time.Instant> getDt() {
    return dt;
  }

  public void setDt(JsonNullable<java.time.Instant> dt) {
    this.dt = dt;
  }

  public Foo nullableDt(java.time.@Nullable Instant nullableDt) {
    this.nullableDt = JsonNullable.of(nullableDt);
    return this;
  }

  /**
   * Get nullableDt
   * @return nullableDt
   */
  @Valid 
  @Schema(name = "nullableDt", requiredMode = Schema.RequiredMode.NOT_REQUIRED, nullable = true)
  @JsonProperty("nullableDt")
  @JacksonXmlProperty(localName = "nullableDt")
  @XmlElement(name = "nullableDt")
  public JsonNullable<java.time.@Nullable Instant> getNullableDt() {
    return nullableDt;
  }

  public void setNullableDt(JsonNullable<java.time.@Nullable Instant> nullableDt) {
    this.nullableDt = nullableDt;
  }

  public Foo binary(org.springframework.core.io.@Nullable Resource binary) {
    this.binary = JsonNullable.of(binary);
    return this;
  }

  /**
   * Get binary
   * @return binary
   */
  @NotNull @Valid 
  @Schema(name = "binary", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("binary")
  @JacksonXmlProperty(localName = "binary")
  @XmlElement(name = "binary")
  public JsonNullable<org.springframework.core.io.Resource> getBinary() {
    return binary;
  }

  public void setBinary(JsonNullable<org.springframework.core.io.Resource> binary) {
    this.binary = binary;
  }

  public Foo nullableBinary(org.springframework.core.io.@Nullable Resource nullableBinary) {
    this.nullableBinary = JsonNullable.of(nullableBinary);
    return this;
  }

  /**
   * Get nullableBinary
   * @return nullableBinary
   */
  @Valid 
  @Schema(name = "nullableBinary", requiredMode = Schema.RequiredMode.NOT_REQUIRED, nullable = true)
  @JsonProperty("nullableBinary")
  @JacksonXmlProperty(localName = "nullableBinary")
  @XmlElement(name = "nullableBinary")
  public JsonNullable<org.springframework.core.io.@Nullable Resource> getNullableBinary() {
    return nullableBinary;
  }

  public void setNullableBinary(JsonNullable<org.springframework.core.io.@Nullable Resource> nullableBinary) {
    this.nullableBinary = nullableBinary;
  }

  public Foo listOfDt(@Nullable List<java.time.Instant> listOfDt) {
    this.listOfDt = JsonNullable.of(listOfDt);
    return this;
  }

  public Foo addListOfDtItem(java.time.Instant listOfDtItem) {
    if (this.listOfDt == null || !this.listOfDt.isPresent() || this.listOfDt.get() == null) {
      this.listOfDt = JsonNullable.of(new ArrayList<>());
    }
    this.listOfDt.get().add(listOfDtItem);
    return this;
  }

  /**
   * Get listOfDt
   * @return listOfDt
   */
  @NotNull 
  @Schema(name = "listOfDt", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("listOfDt")
  @JacksonXmlProperty(localName = "listOfDt")
  @JacksonXmlElementWrapper(useWrapping = false)
  @XmlElement(name = "listOfDt")
  public JsonNullable<List<java.time.Instant>> getListOfDt() {
    return listOfDt;
  }

  public void setListOfDt(JsonNullable<List<java.time.Instant>> listOfDt) {
    this.listOfDt = listOfDt;
  }

  public Foo listMinIntems(@Nullable List<java.time.Instant> listMinIntems) {
    this.listMinIntems = JsonNullable.of(listMinIntems);
    return this;
  }

  public Foo addListMinIntemsItem(java.time.Instant listMinIntemsItem) {
    if (this.listMinIntems == null || !this.listMinIntems.isPresent() || this.listMinIntems.get() == null) {
      this.listMinIntems = JsonNullable.of(new ArrayList<>());
    }
    this.listMinIntems.get().add(listMinIntemsItem);
    return this;
  }

  /**
   * Get listMinIntems
   * @return listMinIntems
   */
  @NotNull @Size(min = 1) 
  @Schema(name = "listMinIntems", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("listMinIntems")
  @JacksonXmlProperty(localName = "listMinIntems")
  @JacksonXmlElementWrapper(useWrapping = false)
  @XmlElement(name = "listMinIntems")
  public JsonNullable<List<java.time.Instant>> getListMinIntems() {
    return listMinIntems;
  }

  public void setListMinIntems(JsonNullable<List<java.time.Instant>> listMinIntems) {
    this.listMinIntems = listMinIntems;
  }

  public Foo nullableListMinIntems(@Nullable List<java.time.Instant> nullableListMinIntems) {
    this.nullableListMinIntems = JsonNullable.of(nullableListMinIntems);
    return this;
  }

  public Foo addNullableListMinIntemsItem(java.time.Instant nullableListMinIntemsItem) {
    if (this.nullableListMinIntems == null || !this.nullableListMinIntems.isPresent() || this.nullableListMinIntems.get() == null) {
      this.nullableListMinIntems = JsonNullable.of(new ArrayList<>());
    }
    this.nullableListMinIntems.get().add(nullableListMinIntemsItem);
    return this;
  }

  /**
   * Get nullableListMinIntems
   * @return nullableListMinIntems
   */
  @Size(min = 1) 
  @Schema(name = "nullableListMinIntems", requiredMode = Schema.RequiredMode.NOT_REQUIRED, nullable = true)
  @JsonProperty("nullableListMinIntems")
  @JacksonXmlProperty(localName = "nullableListMinIntems")
  @JacksonXmlElementWrapper(useWrapping = false)
  @XmlElement(name = "nullableListMinIntems")
  public JsonNullable<@Nullable List<java.time.Instant>> getNullableListMinIntems() {
    return nullableListMinIntems;
  }

  public void setNullableListMinIntems(JsonNullable<@Nullable List<java.time.Instant>> nullableListMinIntems) {
    this.nullableListMinIntems = nullableListMinIntems;
  }

  public Foo requiredDt(java.time.Instant requiredDt) {
    this.requiredDt = requiredDt;
    return this;
  }

  /**
   * Get requiredDt
   * @return requiredDt
   */
  @NotNull @Valid 
  @Schema(name = "requiredDt", requiredMode = Schema.RequiredMode.REQUIRED)
  @JsonProperty("requiredDt")
  @JacksonXmlProperty(localName = "requiredDt")
  @XmlElement(name = "requiredDt")
  public java.time.Instant getRequiredDt() {
    return requiredDt;
  }

  @JsonProperty("requiredDt")
  @JacksonXmlProperty(localName = "requiredDt")
  public void setRequiredDt(java.time.Instant requiredDt) {
    this.requiredDt = requiredDt;
  }

  public Foo number(java.math.@Nullable BigDecimal number) {
    this.number = JsonNullable.of(number);
    return this;
  }

  /**
   * Get number
   * @return number
   */
  @NotNull @Valid 
  @Schema(name = "number", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("number")
  @JacksonXmlProperty(localName = "number")
  @XmlElement(name = "number")
  public JsonNullable<java.math.BigDecimal> getNumber() {
    return number;
  }

  public void setNumber(JsonNullable<java.math.BigDecimal> number) {
    this.number = number;
  }

  public Foo nullableNumber(java.math.@Nullable BigDecimal nullableNumber) {
    this.nullableNumber = JsonNullable.of(nullableNumber);
    return this;
  }

  /**
   * Get nullableNumber
   * @return nullableNumber
   */
  @Valid 
  @Schema(name = "nullableNumber", requiredMode = Schema.RequiredMode.NOT_REQUIRED, nullable = true)
  @JsonProperty("nullableNumber")
  @JacksonXmlProperty(localName = "nullableNumber")
  @XmlElement(name = "nullableNumber")
  public JsonNullable<java.math.@Nullable BigDecimal> getNullableNumber() {
    return nullableNumber;
  }

  public void setNullableNumber(JsonNullable<java.math.@Nullable BigDecimal> nullableNumber) {
    this.nullableNumber = nullableNumber;
  }

  public Foo color(@Nullable String color) {
    this.color = JsonNullable.of(color);
    return this;
  }

  /**
   * Get color
   * @return color
   */
  @NotNull 
  @Schema(name = "color", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("color")
  @JacksonXmlProperty(localName = "color")
  @XmlElement(name = "color")
  public JsonNullable<String> getColor() {
    return color;
  }

  public void setColor(JsonNullable<String> color) {
    this.color = color;
  }

  public Foo requiredColor(String requiredColor) {
    this.requiredColor = requiredColor;
    return this;
  }

  /**
   * Get requiredColor
   * @return requiredColor
   */
  @NotNull 
  @Schema(name = "requiredColor", requiredMode = Schema.RequiredMode.REQUIRED)
  @JsonProperty("requiredColor")
  @JacksonXmlProperty(localName = "requiredColor")
  @XmlElement(name = "requiredColor")
  public String getRequiredColor() {
    return requiredColor;
  }

  @JsonProperty("requiredColor")
  @JacksonXmlProperty(localName = "requiredColor")
  public void setRequiredColor(String requiredColor) {
    this.requiredColor = requiredColor;
  }

  public Foo nullableColor(@Nullable String nullableColor) {
    this.nullableColor = JsonNullable.of(nullableColor);
    return this;
  }

  /**
   * Get nullableColor
   * @return nullableColor
   */
  
  @Schema(name = "nullableColor", requiredMode = Schema.RequiredMode.NOT_REQUIRED, nullable = true)
  @JsonProperty("nullableColor")
  @JacksonXmlProperty(localName = "nullableColor")
  @XmlElement(name = "nullableColor")
  public JsonNullable<@Nullable String> getNullableColor() {
    return nullableColor;
  }

  public void setNullableColor(JsonNullable<@Nullable String> nullableColor) {
    this.nullableColor = nullableColor;
  }

  @Override
  public boolean equals(Object o) {
    if (this == o) {
      return true;
    }
    if (o == null || getClass() != o.getClass()) {
      return false;
    }
    Foo foo = (Foo) o;
    return equalsNullable(this.dt, foo.dt) &&
        equalsNullable(this.nullableDt, foo.nullableDt) &&
        equalsNullable(this.binary, foo.binary) &&
        equalsNullable(this.nullableBinary, foo.nullableBinary) &&
        equalsNullable(this.listOfDt, foo.listOfDt) &&
        equalsNullable(this.listMinIntems, foo.listMinIntems) &&
        equalsNullable(this.nullableListMinIntems, foo.nullableListMinIntems) &&
        Objects.equals(this.requiredDt, foo.requiredDt) &&
        equalsNullable(this.number, foo.number) &&
        equalsNullable(this.nullableNumber, foo.nullableNumber) &&
        equalsNullable(this.color, foo.color) &&
        Objects.equals(this.requiredColor, foo.requiredColor) &&
        equalsNullable(this.nullableColor, foo.nullableColor);
  }

  private static <T> boolean equalsNullable(JsonNullable<T> a, JsonNullable<T> b) {
    return a == b || (a != null && b != null && a.isPresent() && b.isPresent() && Objects.deepEquals(a.get(), b.get()));
  }

  @Override
  public int hashCode() {
    return Objects.hash(hashCodeNullable(dt), hashCodeNullable(nullableDt), hashCodeNullable(binary), hashCodeNullable(nullableBinary), hashCodeNullable(listOfDt), hashCodeNullable(listMinIntems), hashCodeNullable(nullableListMinIntems), requiredDt, hashCodeNullable(number), hashCodeNullable(nullableNumber), hashCodeNullable(color), requiredColor, hashCodeNullable(nullableColor));
  }

  private static <T> int hashCodeNullable(JsonNullable<T> a) {
    if (a == null) {
      return 1;
    }
    return a.isPresent() ? Arrays.deepHashCode(new Object[]{a.get()}) : 31;
  }

  @Override
  public String toString() {
    StringBuilder sb = new StringBuilder();
    sb.append("class Foo {\n");
    sb.append("    dt: ").append(toIndentedString(dt)).append("\n");
    sb.append("    nullableDt: ").append(toIndentedString(nullableDt)).append("\n");
    sb.append("    binary: ").append(toIndentedString(binary)).append("\n");
    sb.append("    nullableBinary: ").append(toIndentedString(nullableBinary)).append("\n");
    sb.append("    listOfDt: ").append(toIndentedString(listOfDt)).append("\n");
    sb.append("    listMinIntems: ").append(toIndentedString(listMinIntems)).append("\n");
    sb.append("    nullableListMinIntems: ").append(toIndentedString(nullableListMinIntems)).append("\n");
    sb.append("    requiredDt: ").append(toIndentedString(requiredDt)).append("\n");
    sb.append("    number: ").append(toIndentedString(number)).append("\n");
    sb.append("    nullableNumber: ").append(toIndentedString(nullableNumber)).append("\n");
    sb.append("    color: ").append(toIndentedString(color)).append("\n");
    sb.append("    requiredColor: ").append(toIndentedString(requiredColor)).append("\n");
    sb.append("    nullableColor: ").append(toIndentedString(nullableColor)).append("\n");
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
  
  public static class Builder {

    private Foo instance;

    public Builder() {
      this(new Foo());
    }

    protected Builder(Foo instance) {
      this.instance = instance;
    }

    protected Builder copyOf(Foo value) { 
      this.instance.setDt(value.dt);
      this.instance.setNullableDt(value.nullableDt);
      this.instance.setBinary(value.binary);
      this.instance.setNullableBinary(value.nullableBinary);
      this.instance.setListOfDt(value.listOfDt);
      this.instance.setListMinIntems(value.listMinIntems);
      this.instance.setNullableListMinIntems(value.nullableListMinIntems);
      this.instance.setRequiredDt(value.requiredDt);
      this.instance.setNumber(value.number);
      this.instance.setNullableNumber(value.nullableNumber);
      this.instance.setColor(value.color);
      this.instance.setRequiredColor(value.requiredColor);
      this.instance.setNullableColor(value.nullableColor);
      return this;
    }

    public Foo.Builder dt(java.time.@Nullable Instant dt) {
      this.instance.dt(dt);
      return this;
    }
    
    public Foo.Builder dt(JsonNullable<java.time.Instant> dt) {
      this.instance.dt = dt;
      return this;
    }
    
    public Foo.Builder nullableDt(java.time.@Nullable Instant nullableDt) {
      this.instance.nullableDt(nullableDt);
      return this;
    }
    
    public Foo.Builder nullableDt(JsonNullable<java.time.@Nullable Instant> nullableDt) {
      this.instance.nullableDt = nullableDt;
      return this;
    }
    
    public Foo.Builder binary(org.springframework.core.io.@Nullable Resource binary) {
      this.instance.binary(binary);
      return this;
    }
    
    public Foo.Builder binary(JsonNullable<org.springframework.core.io.Resource> binary) {
      this.instance.binary = binary;
      return this;
    }
    
    public Foo.Builder nullableBinary(org.springframework.core.io.@Nullable Resource nullableBinary) {
      this.instance.nullableBinary(nullableBinary);
      return this;
    }
    
    public Foo.Builder nullableBinary(JsonNullable<org.springframework.core.io.@Nullable Resource> nullableBinary) {
      this.instance.nullableBinary = nullableBinary;
      return this;
    }
    
    public Foo.Builder listOfDt(@Nullable List<java.time.Instant> listOfDt) {
      this.instance.listOfDt(listOfDt);
      return this;
    }
    
    public Foo.Builder listOfDt(JsonNullable<List<java.time.Instant>> listOfDt) {
      this.instance.listOfDt = listOfDt;
      return this;
    }
    
    public Foo.Builder listMinIntems(@Nullable List<java.time.Instant> listMinIntems) {
      this.instance.listMinIntems(listMinIntems);
      return this;
    }
    
    public Foo.Builder listMinIntems(JsonNullable<List<java.time.Instant>> listMinIntems) {
      this.instance.listMinIntems = listMinIntems;
      return this;
    }
    
    public Foo.Builder nullableListMinIntems(@Nullable List<java.time.Instant> nullableListMinIntems) {
      this.instance.nullableListMinIntems(nullableListMinIntems);
      return this;
    }
    
    public Foo.Builder nullableListMinIntems(JsonNullable<@Nullable List<java.time.Instant>> nullableListMinIntems) {
      this.instance.nullableListMinIntems = nullableListMinIntems;
      return this;
    }
    
    public Foo.Builder requiredDt(java.time.Instant requiredDt) {
      this.instance.requiredDt(requiredDt);
      return this;
    }
    
    public Foo.Builder number(java.math.@Nullable BigDecimal number) {
      this.instance.number(number);
      return this;
    }
    
    public Foo.Builder number(JsonNullable<java.math.BigDecimal> number) {
      this.instance.number = number;
      return this;
    }
    
    public Foo.Builder nullableNumber(java.math.@Nullable BigDecimal nullableNumber) {
      this.instance.nullableNumber(nullableNumber);
      return this;
    }
    
    public Foo.Builder nullableNumber(JsonNullable<java.math.@Nullable BigDecimal> nullableNumber) {
      this.instance.nullableNumber = nullableNumber;
      return this;
    }
    
    public Foo.Builder color(@Nullable String color) {
      this.instance.color(color);
      return this;
    }
    
    public Foo.Builder color(JsonNullable<String> color) {
      this.instance.color = color;
      return this;
    }
    
    public Foo.Builder requiredColor(String requiredColor) {
      this.instance.requiredColor(requiredColor);
      return this;
    }
    
    public Foo.Builder nullableColor(@Nullable String nullableColor) {
      this.instance.nullableColor(nullableColor);
      return this;
    }
    
    public Foo.Builder nullableColor(JsonNullable<@Nullable String> nullableColor) {
      this.instance.nullableColor = nullableColor;
      return this;
    }
    
    /**
    * returns a built Foo instance.
    *
    * The builder is not reusable (NullPointerException)
    */
    public Foo build() {
      try {
        return this.instance;
      } finally {
        // ensure that this.instance is not reused
        this.instance = null;
      }
    }

    @Override
    public String toString() {
      return getClass() + "=(" + instance + ")";
    }
  }

  /**
  * Create a builder with no initialized field (except for the default values).
  */
  public static Foo.Builder builder() {
    return new Foo.Builder();
  }

  /**
  * Create a builder with a shallow copy of this instance.
  */
  public Foo.Builder toBuilder() {
    Foo.Builder builder = new Foo.Builder();
    return builder.copyOf(this);
  }

}

