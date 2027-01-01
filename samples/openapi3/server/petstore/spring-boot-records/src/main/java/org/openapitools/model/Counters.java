package org.openapitools.model;

import com.fasterxml.jackson.annotation.JsonAnyGetter;
import com.fasterxml.jackson.annotation.JsonAnySetter;
import com.fasterxml.jackson.annotation.JsonCreator;
import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.annotation.JsonProperty;
import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.annotation.Generated;
import jakarta.validation.Valid;
import jakarta.validation.constraints.*;
import java.net.URI;
import java.time.OffsetDateTime;
import java.util.*;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import org.springframework.lang.Nullable;

/**
 * Counters
 */

@Generated(value = "org.openapitools.codegen.languages.SpringCodegen", comments = "Generator version: 7.30.0-SNAPSHOT")
public final class Counters {

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private @Nullable String id;

  @JsonInclude(JsonInclude.Include.NON_NULL)
  private List<@Size(max = 5, message = "at most five codes") Set<@Pattern(regexp = "^[0-9]{10,15}$", message = "invalid code") String>> groups = new ArrayList<>();

  public Counters id(@Nullable String id) {
    this.id = id;
    return this;
  }

  /**
   * Get id
   * @return id
   */
  
  @Schema(name = "id", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("id")
  public @Nullable String getId() {
    return id;
  }

  @JsonProperty("id")
  public void setId(@Nullable String id) {
    this.id = id;
  }

  public Counters groups(List<@Size(max = 5, message = "at most five codes") Set<@Pattern(regexp = "^[0-9]{10,15}$", message = "invalid code") String>> groups) {
    this.groups = groups;
    return this;
  }

  public Counters addGroupsItem(Set<@Pattern(regexp = "^[0-9]{10,15}$", message = "invalid code") String> groupsItem) {
    if (this.groups == null) {
      this.groups = new ArrayList<>();
    }
    this.groups.add(groupsItem);
    return this;
  }

  /**
   * Get groups
   * @return groups
   */
  @Size(max = 10) 
  @Schema(name = "groups", example = "[[\"1234567890\"]]", requiredMode = Schema.RequiredMode.NOT_REQUIRED)
  @JsonProperty("groups")
  public List<@Size(max = 5, message = "at most five codes") Set<@Pattern(regexp = "^[0-9]{10,15}$", message = "invalid code") String>> getGroups() {
    return groups;
  }

  @JsonProperty("groups")
  public void setGroups(List<@Size(max = 5, message = "at most five codes") Set<@Pattern(regexp = "^[0-9]{10,15}$", message = "invalid code") String>> groups) {
    this.groups = groups;
  }
    /**
    * A container for additional, undeclared properties.
    * This is a holder for any undeclared properties as specified with
    * the 'additionalProperties' keyword in the OAS document.
    */
    private Map<String, Integer> additionalProperties;

    /**
    * Set the additional (undeclared) property with the specified name and value.
    * If the property does not already exist, create it otherwise replace it.
    */
    @JsonAnySetter
    public Counters putAdditionalProperty(String key, Integer value) {
        if (this.additionalProperties == null) {
            this.additionalProperties = new HashMap<String, Integer>();
        }
        this.additionalProperties.put(key, value);
        return this;
    }

    /**
    * Return the additional (undeclared) property.
    */
    @JsonAnyGetter
    public Map<String, Integer> getAdditionalProperties() {
        return additionalProperties;
    }

    /**
    * Return the additional (undeclared) property with the specified name.
    */
    public Integer getAdditionalProperty(String key) {
        if (this.additionalProperties == null) {
            return null;
        }
        return this.additionalProperties.get(key);
    }

  @Override
  public boolean equals(Object o) {
    if (this == o) {
      return true;
    }
    if (o == null || getClass() != o.getClass()) {
      return false;
    }
    Counters counters = (Counters) o;
    return Objects.equals(this.id, counters.id) &&
        Objects.equals(this.groups, counters.groups) &&
    Objects.equals(this.additionalProperties, counters.additionalProperties);
  }

  @Override
  public int hashCode() {
    return Objects.hash(id, groups, additionalProperties);
  }

  @Override
  public String toString() {
    StringBuilder sb = new StringBuilder();
    sb.append("class Counters {\n");
    sb.append("    id: ").append(toIndentedString(id)).append("\n");
    sb.append("    groups: ").append(toIndentedString(groups)).append("\n");
    
    sb.append("    additionalProperties: ").append(toIndentedString(additionalProperties)).append("\n");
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

    private Counters instance;

    public Builder() {
      this(new Counters());
    }

    protected Builder(Counters instance) {
      this.instance = instance;
    }

    protected Builder copyOf(Counters value) { 
      this.instance.setId(value.id);
      this.instance.setGroups(value.groups);
      this.instance.additionalProperties = value.additionalProperties;
      return this;
    }

    public Counters.Builder id(String id) {
      this.instance.id(id);
      return this;
    }
    
    public Counters.Builder groups(List<Set<String>> groups) {
      this.instance.groups(groups);
      return this;
    }
    
    public Counters.Builder additionalProperties(Map<String, Integer> additionalProperties) {
      this.instance.additionalProperties = additionalProperties;
      return this;
    }

    /**
    * returns a built Counters instance.
    *
    * The builder is not reusable (NullPointerException)
    */
    public Counters build() {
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
  public static Counters.Builder builder() {
    return new Counters.Builder();
  }

  /**
  * Create a builder with a shallow copy of this instance.
  */
  public Counters.Builder toBuilder() {
    Counters.Builder builder = new Counters.Builder();
    return builder.copyOf(this);
  }

}

