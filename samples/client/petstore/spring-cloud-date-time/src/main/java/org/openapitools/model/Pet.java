package org.openapitools.model;

import com.fasterxml.jackson.annotation.JsonCreator;
import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.annotation.JsonProperty;
import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.annotation.Generated;
import jakarta.validation.Valid;
import jakarta.validation.constraints.*;
import java.math.BigDecimal;
import java.net.URI;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.OffsetDateTime;
import java.util.*;
import java.util.Objects;
import org.springframework.format.annotation.DateTimeFormat;
import org.springframework.lang.Nullable;

/**
 * Pet
 */

@Generated(value = "org.openapitools.codegen.languages.SpringCodegen", comments = "Generator version: 7.30.0-SNAPSHOT")
public class Pet {

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private String atType;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable Integer age;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable Boolean happy;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable BigDecimal price;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  @DateTimeFormat(iso = DateTimeFormat.ISO.DATE_TIME)
  private @Nullable OffsetDateTime lastFeed;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  @DateTimeFormat(iso = DateTimeFormat.ISO.DATE)
  private @Nullable LocalDate dateOfBirth;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable LocalTime feedingTime;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable LocalDateTime adoptionDate;

  public Pet() {
    super();
  }

  /**
   * Constructor with only required parameters
   */
  public Pet(String atType) {
    this.atType = atType;
  }

  public Pet atType(String atType) {
    this.atType = atType;
    return this;
  }

  /**
   * Get atType
   * @return atType
   */
  @NotNull 
  @Schema(name = "@type", requiredMode = Schema.RequiredMode.REQUIRED)
  @JsonProperty("@type")
  public String getAtType() {
    return atType;
  }

  @JsonProperty("@type")
  public void setAtType(String atType) {
    this.atType = atType;
  }

  public Pet age(@Nullable Integer age) {
    this.age = age;
    return this;
  }

  /**
   * Get age
   * @return age
   */
  
  @Schema(name = "age", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("age")
  public @Nullable Integer getAge() {
    return age;
  }

  @JsonProperty("age")
  public void setAge(@Nullable Integer age) {
    this.age = age;
  }

  public Pet happy(@Nullable Boolean happy) {
    this.happy = happy;
    return this;
  }

  /**
   * Get happy
   * @return happy
   */
  
  @Schema(name = "happy", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("happy")
  public @Nullable Boolean getHappy() {
    return happy;
  }

  @JsonProperty("happy")
  public void setHappy(@Nullable Boolean happy) {
    this.happy = happy;
  }

  public Pet price(@Nullable BigDecimal price) {
    this.price = price;
    return this;
  }

  /**
   * Get price
   * @return price
   */
  @Valid 
  @Schema(name = "price", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("price")
  public @Nullable BigDecimal getPrice() {
    return price;
  }

  @JsonProperty("price")
  public void setPrice(@Nullable BigDecimal price) {
    this.price = price;
  }

  public Pet lastFeed(@Nullable OffsetDateTime lastFeed) {
    this.lastFeed = lastFeed;
    return this;
  }

  /**
   * Get lastFeed
   * @return lastFeed
   */
  @Valid 
  @Schema(name = "lastFeed", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("lastFeed")
  public @Nullable OffsetDateTime getLastFeed() {
    return lastFeed;
  }

  @JsonProperty("lastFeed")
  public void setLastFeed(@Nullable OffsetDateTime lastFeed) {
    this.lastFeed = lastFeed;
  }

  public Pet dateOfBirth(@Nullable LocalDate dateOfBirth) {
    this.dateOfBirth = dateOfBirth;
    return this;
  }

  /**
   * Get dateOfBirth
   * @return dateOfBirth
   */
  @Valid 
  @Schema(name = "dateOfBirth", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("dateOfBirth")
  public @Nullable LocalDate getDateOfBirth() {
    return dateOfBirth;
  }

  @JsonProperty("dateOfBirth")
  public void setDateOfBirth(@Nullable LocalDate dateOfBirth) {
    this.dateOfBirth = dateOfBirth;
  }

  public Pet feedingTime(@Nullable LocalTime feedingTime) {
    this.feedingTime = feedingTime;
    return this;
  }

  /**
   * Get feedingTime
   * @return feedingTime
   */
  @Valid 
  @Schema(name = "feedingTime", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("feedingTime")
  public @Nullable LocalTime getFeedingTime() {
    return feedingTime;
  }

  @JsonProperty("feedingTime")
  public void setFeedingTime(@Nullable LocalTime feedingTime) {
    this.feedingTime = feedingTime;
  }

  public Pet adoptionDate(@Nullable LocalDateTime adoptionDate) {
    this.adoptionDate = adoptionDate;
    return this;
  }

  /**
   * Get adoptionDate
   * @return adoptionDate
   */
  @Valid 
  @Schema(name = "adoptionDate", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("adoptionDate")
  public @Nullable LocalDateTime getAdoptionDate() {
    return adoptionDate;
  }

  @JsonProperty("adoptionDate")
  public void setAdoptionDate(@Nullable LocalDateTime adoptionDate) {
    this.adoptionDate = adoptionDate;
  }

  @Override
  public boolean equals(Object o) {
    if (this == o) {
      return true;
    }
    if (o == null || getClass() != o.getClass()) {
      return false;
    }
    Pet pet = (Pet) o;
    return Objects.equals(this.atType, pet.atType) &&
        Objects.equals(this.age, pet.age) &&
        Objects.equals(this.happy, pet.happy) &&
        Objects.equals(this.price, pet.price) &&
        Objects.equals(this.lastFeed, pet.lastFeed) &&
        Objects.equals(this.dateOfBirth, pet.dateOfBirth) &&
        Objects.equals(this.feedingTime, pet.feedingTime) &&
        Objects.equals(this.adoptionDate, pet.adoptionDate);
  }

  @Override
  public int hashCode() {
    return Objects.hash(atType, age, happy, price, lastFeed, dateOfBirth, feedingTime, adoptionDate);
  }

  @Override
  public String toString() {
    StringBuilder sb = new StringBuilder();
    sb.append("class Pet {\n");
    sb.append("    atType: ").append(toIndentedString(atType)).append("\n");
    sb.append("    age: ").append(toIndentedString(age)).append("\n");
    sb.append("    happy: ").append(toIndentedString(happy)).append("\n");
    sb.append("    price: ").append(toIndentedString(price)).append("\n");
    sb.append("    lastFeed: ").append(toIndentedString(lastFeed)).append("\n");
    sb.append("    dateOfBirth: ").append(toIndentedString(dateOfBirth)).append("\n");
    sb.append("    feedingTime: ").append(toIndentedString(feedingTime)).append("\n");
    sb.append("    adoptionDate: ").append(toIndentedString(adoptionDate)).append("\n");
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

