package org.openapitools.model;

import io.swagger.annotations.ApiModel;
import io.swagger.annotations.ApiModelProperty;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import org.joda.time.LocalDate;
import org.openapitools.jackson.nullable.JsonNullable;
import java.io.Serializable;
import javax.validation.constraints.*;
import javax.validation.Valid;

import io.swagger.annotations.*;
import java.util.Objects;
import com.fasterxml.jackson.annotation.JsonProperty;
import com.fasterxml.jackson.annotation.JsonCreator;
import com.fasterxml.jackson.annotation.JsonValue;
import com.fasterxml.jackson.annotation.JsonTypeName;
import java.util.Map;
import java.util.HashMap;
import com.fasterxml.jackson.annotation.JsonAnySetter;
import com.fasterxml.jackson.annotation.JsonAnyGetter;
import com.fasterxml.jackson.annotation.JsonFormat;
import com.fasterxml.jackson.annotation.JsonIgnore;
import org.openapitools.jackson.nullable.JsonNullable;
import javax.xml.bind.annotation.XmlElement;
import javax.xml.bind.annotation.XmlRootElement;
import javax.xml.bind.annotation.XmlAccessType;
import javax.xml.bind.annotation.XmlAccessorType;
import javax.xml.bind.annotation.XmlType;
import javax.xml.bind.annotation.XmlEnum;
import javax.xml.bind.annotation.XmlEnumValue;



@JsonTypeName("NullableClass")
@JsonFormat(shape=JsonFormat.Shape.OBJECT)
@javax.annotation.Generated(value = "org.openapitools.codegen.languages.JavaJAXRSSpecServerCodegen", comments = "Generator version: 7.30.0-SNAPSHOT")    @XmlAccessorType(XmlAccessType.FIELD)
     @XmlType(name = "NullableClass", propOrder =
    { "integerProp", "numberProp", "booleanProp", "stringProp", "dateProp", "datetimeProp", "arrayNullableProp", "arrayAndItemsNullableProp", "arrayItemsNullable", "objectNullableProp", "objectAndItemsNullableProp", "objectItemsNullable"
    })
    
    

public class NullableClass extends HashMap<String, Object> implements Serializable {
  private Integer integerProp;
  private BigDecimal numberProp;
  private Boolean booleanProp;
  private String stringProp;
  private LocalDate dateProp;
  private Date datetimeProp;
  private List<Object> arrayNullableProp;
  private List<Object> arrayAndItemsNullableProp;
  private List<Object> arrayItemsNullable = new ArrayList<>();
  private Map<String, Object> objectNullableProp;
  private Map<String, Object> objectAndItemsNullableProp;
  private Map<String, Object> objectItemsNullable = new HashMap<>();

  public NullableClass() {
  }

  /**
   **/
  public NullableClass integerProp(Integer integerProp) {
    this.integerProp = integerProp;
    return this;
  }

      @XmlElement(name="integer_prop")
  
  @ApiModelProperty(value = "")
  @JsonProperty("integer_prop")
  public Integer getIntegerProp() {
    return integerProp;
  }

  @JsonProperty("integer_prop")
  public void setIntegerProp(Integer integerProp) {
    this.integerProp = integerProp;
  }

  /**
   **/
  public NullableClass numberProp(BigDecimal numberProp) {
    this.numberProp = numberProp;
    return this;
  }

      @XmlElement(name="number_prop")
  
  @ApiModelProperty(value = "")
  @JsonProperty("number_prop")
  @Valid public BigDecimal getNumberProp() {
    return numberProp;
  }

  @JsonProperty("number_prop")
  public void setNumberProp(BigDecimal numberProp) {
    this.numberProp = numberProp;
  }

  /**
   **/
  public NullableClass booleanProp(Boolean booleanProp) {
    this.booleanProp = booleanProp;
    return this;
  }

      @XmlElement(name="boolean_prop")
  
  @ApiModelProperty(value = "")
  @JsonProperty("boolean_prop")
  public Boolean getBooleanProp() {
    return booleanProp;
  }

  @JsonProperty("boolean_prop")
  public void setBooleanProp(Boolean booleanProp) {
    this.booleanProp = booleanProp;
  }

  /**
   **/
  public NullableClass stringProp(String stringProp) {
    this.stringProp = stringProp;
    return this;
  }

      @XmlElement(name="string_prop")
  
  @ApiModelProperty(value = "")
  @JsonProperty("string_prop")
  public String getStringProp() {
    return stringProp;
  }

  @JsonProperty("string_prop")
  public void setStringProp(String stringProp) {
    this.stringProp = stringProp;
  }

  /**
   **/
  public NullableClass dateProp(LocalDate dateProp) {
    this.dateProp = dateProp;
    return this;
  }

      @XmlElement(name="date_prop")
  
  @ApiModelProperty(value = "")
  @JsonProperty("date_prop")
  public LocalDate getDateProp() {
    return dateProp;
  }

  @JsonProperty("date_prop")
  public void setDateProp(LocalDate dateProp) {
    this.dateProp = dateProp;
  }

  /**
   **/
  public NullableClass datetimeProp(Date datetimeProp) {
    this.datetimeProp = datetimeProp;
    return this;
  }

      @XmlElement(name="datetime_prop")
  
  @ApiModelProperty(value = "")
  @JsonProperty("datetime_prop")
  public Date getDatetimeProp() {
    return datetimeProp;
  }

  @JsonProperty("datetime_prop")
  public void setDatetimeProp(Date datetimeProp) {
    this.datetimeProp = datetimeProp;
  }

  /**
   **/
  public NullableClass arrayNullableProp(List<Object> arrayNullableProp) {
    this.arrayNullableProp = arrayNullableProp;
    return this;
  }

      @XmlElement(name="array_nullable_prop")
  
  @ApiModelProperty(value = "")
  @JsonProperty("array_nullable_prop")
  public List<Object> getArrayNullableProp() {
    return arrayNullableProp;
  }

  @JsonProperty("array_nullable_prop")
  public void setArrayNullableProp(List<Object> arrayNullableProp) {
    this.arrayNullableProp = arrayNullableProp;
  }

  public NullableClass addArrayNullablePropItem(Object arrayNullablePropItem) {
    if (this.arrayNullableProp == null) {
      this.arrayNullableProp = new ArrayList<>();
    }

    this.arrayNullableProp.add(arrayNullablePropItem);
    return this;
  }

  public NullableClass removeArrayNullablePropItem(Object arrayNullablePropItem) {
    if (arrayNullablePropItem != null && this.arrayNullableProp != null) {
      this.arrayNullableProp.remove(arrayNullablePropItem);
    }

    return this;
  }
  /**
   **/
  public NullableClass arrayAndItemsNullableProp(List<Object> arrayAndItemsNullableProp) {
    this.arrayAndItemsNullableProp = arrayAndItemsNullableProp;
    return this;
  }

      @XmlElement(name="array_and_items_nullable_prop")
  
  @ApiModelProperty(value = "")
  @JsonProperty("array_and_items_nullable_prop")
  public List<Object> getArrayAndItemsNullableProp() {
    return arrayAndItemsNullableProp;
  }

  @JsonProperty("array_and_items_nullable_prop")
  public void setArrayAndItemsNullableProp(List<Object> arrayAndItemsNullableProp) {
    this.arrayAndItemsNullableProp = arrayAndItemsNullableProp;
  }

  public NullableClass addArrayAndItemsNullablePropItem(Object arrayAndItemsNullablePropItem) {
    if (this.arrayAndItemsNullableProp == null) {
      this.arrayAndItemsNullableProp = new ArrayList<>();
    }

    this.arrayAndItemsNullableProp.add(arrayAndItemsNullablePropItem);
    return this;
  }

  public NullableClass removeArrayAndItemsNullablePropItem(Object arrayAndItemsNullablePropItem) {
    if (arrayAndItemsNullablePropItem != null && this.arrayAndItemsNullableProp != null) {
      this.arrayAndItemsNullableProp.remove(arrayAndItemsNullablePropItem);
    }

    return this;
  }
  /**
   **/
  public NullableClass arrayItemsNullable(List<Object> arrayItemsNullable) {
    this.arrayItemsNullable = arrayItemsNullable;
    return this;
  }

      @XmlElement(name="array_items_nullable")
  
  @ApiModelProperty(value = "")
  @JsonProperty("array_items_nullable")
  public List<Object> getArrayItemsNullable() {
    return arrayItemsNullable;
  }

  @JsonProperty("array_items_nullable")
  public void setArrayItemsNullable(List<Object> arrayItemsNullable) {
    this.arrayItemsNullable = arrayItemsNullable;
  }

  public NullableClass addArrayItemsNullableItem(Object arrayItemsNullableItem) {
    if (this.arrayItemsNullable == null) {
      this.arrayItemsNullable = new ArrayList<>();
    }

    this.arrayItemsNullable.add(arrayItemsNullableItem);
    return this;
  }

  public NullableClass removeArrayItemsNullableItem(Object arrayItemsNullableItem) {
    if (arrayItemsNullableItem != null && this.arrayItemsNullable != null) {
      this.arrayItemsNullable.remove(arrayItemsNullableItem);
    }

    return this;
  }
  /**
   **/
  public NullableClass objectNullableProp(Map<String, Object> objectNullableProp) {
    this.objectNullableProp = objectNullableProp;
    return this;
  }

      @XmlElement(name="object_nullable_prop")
  
  @ApiModelProperty(value = "")
  @JsonProperty("object_nullable_prop")
  public Map<String, Object> getObjectNullableProp() {
    return objectNullableProp;
  }

  @JsonProperty("object_nullable_prop")
  public void setObjectNullableProp(Map<String, Object> objectNullableProp) {
    this.objectNullableProp = objectNullableProp;
  }

  public NullableClass putObjectNullablePropItem(String key, Object objectNullablePropItem) {
    if (this.objectNullableProp == null) {
      this.objectNullableProp = new HashMap<>();
    }

    this.objectNullableProp.put(key, objectNullablePropItem);
    return this;
  }

  public NullableClass removeObjectNullablePropItem(String key) {
    if (this.objectNullableProp != null) {
      this.objectNullableProp.remove(key);
    }

    return this;
  }
  /**
   **/
  public NullableClass objectAndItemsNullableProp(Map<String, Object> objectAndItemsNullableProp) {
    this.objectAndItemsNullableProp = objectAndItemsNullableProp;
    return this;
  }

      @XmlElement(name="object_and_items_nullable_prop")
  
  @ApiModelProperty(value = "")
  @JsonProperty("object_and_items_nullable_prop")
  public Map<String, Object> getObjectAndItemsNullableProp() {
    return objectAndItemsNullableProp;
  }

  @JsonProperty("object_and_items_nullable_prop")
  public void setObjectAndItemsNullableProp(Map<String, Object> objectAndItemsNullableProp) {
    this.objectAndItemsNullableProp = objectAndItemsNullableProp;
  }

  public NullableClass putObjectAndItemsNullablePropItem(String key, Object objectAndItemsNullablePropItem) {
    if (this.objectAndItemsNullableProp == null) {
      this.objectAndItemsNullableProp = new HashMap<>();
    }

    this.objectAndItemsNullableProp.put(key, objectAndItemsNullablePropItem);
    return this;
  }

  public NullableClass removeObjectAndItemsNullablePropItem(String key) {
    if (this.objectAndItemsNullableProp != null) {
      this.objectAndItemsNullableProp.remove(key);
    }

    return this;
  }
  /**
   **/
  public NullableClass objectItemsNullable(Map<String, Object> objectItemsNullable) {
    this.objectItemsNullable = objectItemsNullable;
    return this;
  }

      @XmlElement(name="object_items_nullable")
  
  @ApiModelProperty(value = "")
  @JsonProperty("object_items_nullable")
  public Map<String, Object> getObjectItemsNullable() {
    return objectItemsNullable;
  }

  @JsonProperty("object_items_nullable")
  public void setObjectItemsNullable(Map<String, Object> objectItemsNullable) {
    this.objectItemsNullable = objectItemsNullable;
  }

  public NullableClass putObjectItemsNullableItem(String key, Object objectItemsNullableItem) {
    if (this.objectItemsNullable == null) {
      this.objectItemsNullable = new HashMap<>();
    }

    this.objectItemsNullable.put(key, objectItemsNullableItem);
    return this;
  }

  public NullableClass removeObjectItemsNullableItem(String key) {
    if (this.objectItemsNullable != null) {
      this.objectItemsNullable.remove(key);
    }

    return this;
  }
  // Keep Jackson from exposing the map's isEmpty() as an "empty" property.
  @Override
  @JsonIgnore
  public boolean isEmpty() {
    return super.isEmpty();
  }

  /**
   * Set the additional (undeclared) property with the specified name and value.
   * Creates the property if it does not already exist, otherwise replaces it.
   * @param key the name of the property
   * @param value the value of the property
   * @return self reference
   */
  @JsonAnySetter
  public NullableClass putAdditionalProperty(String key, Object value) {
    this.put(key, value);
    return this;
  }

  /**
   * Return the additional (undeclared) properties.
   * @return the additional (undeclared) properties
   */
  @JsonAnyGetter
  public Map<String, Object> getAdditionalProperties() {
    return this;
  }

  /**
   * Return the additional (undeclared) property with the specified name.
   * @param key the name of the property
   * @return the additional (undeclared) property with the specified name
   */
  public Object getAdditionalProperty(String key) {
    return this.get(key);
  }

  @Override
  public boolean equals(Object o) {
    if (this == o) {
      return true;
    }
    if (o == null || getClass() != o.getClass()) {
      return false;
    }
    NullableClass nullableClass = (NullableClass) o;
    return Objects.equals(this.integerProp, nullableClass.integerProp) &&
        Objects.equals(this.numberProp, nullableClass.numberProp) &&
        Objects.equals(this.booleanProp, nullableClass.booleanProp) &&
        Objects.equals(this.stringProp, nullableClass.stringProp) &&
        Objects.equals(this.dateProp, nullableClass.dateProp) &&
        Objects.equals(this.datetimeProp, nullableClass.datetimeProp) &&
        Objects.equals(this.arrayNullableProp, nullableClass.arrayNullableProp) &&
        Objects.equals(this.arrayAndItemsNullableProp, nullableClass.arrayAndItemsNullableProp) &&
        Objects.equals(this.arrayItemsNullable, nullableClass.arrayItemsNullable) &&
        Objects.equals(this.objectNullableProp, nullableClass.objectNullableProp) &&
        Objects.equals(this.objectAndItemsNullableProp, nullableClass.objectAndItemsNullableProp) &&
        Objects.equals(this.objectItemsNullable, nullableClass.objectItemsNullable) &&
        super.equals(o);
  }

  @Override
  public int hashCode() {
    return Objects.hash(integerProp, numberProp, booleanProp, stringProp, dateProp, datetimeProp, arrayNullableProp, arrayAndItemsNullableProp, arrayItemsNullable, objectNullableProp, objectAndItemsNullableProp, objectItemsNullable, super.hashCode());
  }

  @Override
  public String toString() {
    StringBuilder sb = new StringBuilder();
    sb.append("class NullableClass {\n");
    sb.append("    ").append(toIndentedString(super.toString())).append("\n");
    sb.append("    integerProp: ").append(toIndentedString(integerProp)).append("\n");
    sb.append("    numberProp: ").append(toIndentedString(numberProp)).append("\n");
    sb.append("    booleanProp: ").append(toIndentedString(booleanProp)).append("\n");
    sb.append("    stringProp: ").append(toIndentedString(stringProp)).append("\n");
    sb.append("    dateProp: ").append(toIndentedString(dateProp)).append("\n");
    sb.append("    datetimeProp: ").append(toIndentedString(datetimeProp)).append("\n");
    sb.append("    arrayNullableProp: ").append(toIndentedString(arrayNullableProp)).append("\n");
    sb.append("    arrayAndItemsNullableProp: ").append(toIndentedString(arrayAndItemsNullableProp)).append("\n");
    sb.append("    arrayItemsNullable: ").append(toIndentedString(arrayItemsNullable)).append("\n");
    sb.append("    objectNullableProp: ").append(toIndentedString(objectNullableProp)).append("\n");
    sb.append("    objectAndItemsNullableProp: ").append(toIndentedString(objectAndItemsNullableProp)).append("\n");
    sb.append("    objectItemsNullable: ").append(toIndentedString(objectItemsNullable)).append("\n");
    sb.append("}");
    return sb.toString();
  }

  /**
   * Convert the given object to string with each line indented by 4 spaces
   * (except the first line).
   */
  private String toIndentedString(Object o) {
    return o == null ? "null" : o.toString().replace("\n", "\n    ");
  }


}
