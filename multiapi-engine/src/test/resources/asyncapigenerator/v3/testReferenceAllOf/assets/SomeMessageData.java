package com.sngular.scsplugin.testreferenceallof.model;

import java.util.Objects;

import com.fasterxml.jackson.databind.annotation.JsonDeserialize;
import com.fasterxml.jackson.databind.annotation.JsonPOJOBuilder;
import com.fasterxml.jackson.annotation.JsonProperty;
import io.swagger.v3.oas.annotations.media.Schema;

@JsonDeserialize(builder = SomeMessageData.SomeMessageDataBuilder.class)
public class SomeMessageData {

  @JsonProperty(value ="value")
  private String value;

  private SomeMessageData(SomeMessageDataBuilder builder) {
    this.value = builder.value;

  }

  public static SomeMessageData.SomeMessageDataBuilder builder() {
    return new SomeMessageData.SomeMessageDataBuilder();
  }

  @JsonPOJOBuilder(buildMethodName = "build", withPrefix = "")
  public static class SomeMessageDataBuilder {

    private String value;

    public SomeMessageData.SomeMessageDataBuilder value(String value) {
      this.value = value;
      return this;
    }

    public SomeMessageData build() {
      SomeMessageData someMessageData = new SomeMessageData(this);
      return someMessageData;
    }
  }

  @Schema(name = "value", required = false)
  public String getValue() {
    return value;
  }
  public void setValue(String value) {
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
    SomeMessageData someMessageData = (SomeMessageData) o;
    return Objects.equals(this.value, someMessageData.value);
  }

  @Override
  public int hashCode() {
    return Objects.hash(value);
  }

  @Override
  public String toString() {
    StringBuilder sb = new StringBuilder();
    sb.append("SomeMessageData{");
    sb.append(" value:").append(value);
    sb.append("}");
    return sb.toString();
  }


}
