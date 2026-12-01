package com.sngular.multifileplugin.testCoconutSchema.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import java.util.List;
import java.util.ArrayList;
import javax.validation.Valid;
import lombok.Builder;
import lombok.Singular;
import lombok.Value;
import lombok.extern.jackson.Jacksonized;

@Value
public class ObjectFieldDTO {

  @JsonProperty(value ="requiredValues")
  @Singular(value = "requiredValue", ignoreNullCollections = true)
  private List<String> requiredValues;

  @JsonProperty(value ="type")
  private String type;

  @JsonProperty(value ="properties")
  @Singular(value = "property", ignoreNullCollections = true)
  private List<@Valid FieldDTO> properties;

  @JsonProperty(value ="defaultValues")
  @Singular(value = "defaultValue", ignoreNullCollections = true)
  private List<Object> defaultValues;

  @JsonProperty(value ="name")
  private String name;


  @Builder
  @Jacksonized
  private ObjectFieldDTO(List<String> requiredValues, String type, List<FieldDTO> properties, List<Object> defaultValues, String name) {
    this.requiredValues = requiredValues;
    this.type = type;
    this.properties = properties;
    this.defaultValues = defaultValues;
    this.name = name;

  }

}
