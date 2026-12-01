<#ftl output_format="plainText">
<#assign words = ["abstract", "assert", "boolean", "break", "byte", "case", "catch", "char", "class", "const", "continue", "default", "double", "do", "else", "enum", "extends", "false", "final", "finally", "float", "for", "goto", "if", "implements", "import", "instanceof", "int", "interface", "long", "native", "new", "null", "package", "private", "protected", "public", "return", "short", "static", "strictfp", "super", "switch", "synchronized", "this", "throw", "throws", "transient", "true", "try", "void", "volatile", "while"]>
<#function calculateSafeName propertyName ender const="">
    <#if words?seq_contains(propertyName?uncap_first) || propertyName?matches("[0-9].*")>
        <#if const?has_content>
          <#return getConstValue("_"+propertyName, ender, const)/>
        <#else>
          <#return getConstValue ("_"+propertyName, ender)/>
        </#if>
    <#else >
      <#return getConstValue(propertyName, ender, const)/>
    </#if>
</#function>
<#function calculateAccessorSuffix propertyName>
    <#if ("get" + propertyName?cap_first) == "getClass">
        <#return calculateSafeName (propertyName, "")/>
    <#else>
        <#return propertyName?cap_first/>
    </#if>
</#function>
<#function calculateSingularSafeName propertyName>
    <#local pluralName = calculateSafeName (propertyName, "")>
    <#local singularName = calculateSafeName (singularizeName (propertyName), "")>
    <#if singularName == pluralName>
        <#return "_" + singularName/>
    <#else>
        <#return singularName/>
    </#if>
</#function>
<#function createSimpleType field>
    ${calculateSafeName (field.fieldName, ";", field.constValue)}
</#function>
<#function singularizeName propertyName>
    <#if propertyName?matches(".*ies")>
        <#return propertyName?remove_ending("ies")+"y"/>
    <#elseif propertyName?matches(".*s")>
        <#return propertyName?remove_ending("s")/>
    <#elseif propertyName?matches(".*List")>
        <#return propertyName?remove_ending("List")/>
    <#else >
        <#return  "_"+propertyName/>
    </#if>
</#function>
<#function hasConstValue field>
  <#return field.constValue?has_content />
</#function>
<#function requireFinal field>
    <#if field.required == true || hasConstValue(field)>
      <#return "final "/>
    <#else >
      <#return ""/>
    </#if>
</#function>
<#function checkIfShouldSet field>
    <<#return !(field.required == true || hasConstValue(field))>
</#function>
<#function getConstValue fieldName ender value="">
    <#if value?has_content>
        <#return fieldName +" = " + renderValue (value) + ender/>
    <#else >
        <#return fieldName + ender/>
    </#if>
</#function>
<#function renderValue value="">
  <#if value?is_boolean>
    <#return value == true>
  <#elseif value?is_number>
    <#return value>
  <#elseif value?is_string>
    <#return '\"${value}\"'>
  </#if>
</#function>
<#function calculateMaxAnnotation dataType>
    <#if dataType.baseType?lower_case == "bigdecimal">
        <#return "@MaxBigDecimal" >
    <#elseif dataType.baseType?lower_case == "long">
        <#return "@MaxLong" >
    <#elseif dataType.baseType?lower_case == "integer">
        <#return "@MaxInteger" >
    <#elseif dataType.baseType?lower_case == "float">
        <#return "@MaxFloat" >
    <#elseif dataType.baseType?lower_case == "double">
        <#return "@MaxDouble" >
    </#if>
</#function>
<#function calculateMinAnnotation dataType>
    <#if dataType.baseType?lower_case == "bigdecimal">
        <#return "@MinBigDecimal" >
    <#elseif dataType.baseType?lower_case == "long">
        <#return "@MinLong" >
    <#elseif dataType.baseType?lower_case == "integer">
        <#return "@MinInteger" >
    <#elseif dataType.baseType?lower_case == "float">
        <#return "@MinFloat" >
    <#elseif dataType.baseType?lower_case == "double">
        <#return "@MinDouble" >
    </#if>
</#function>
package ${packageModel};

import java.util.Objects;

<#if usePactAnnotation>
import com.sngular.annotation.pact.PactDslBodyBuilder;
</#if>
import ${jacksonPackage}.databind.annotation.JsonDeserialize;
import ${jacksonPackage}.databind.annotation.JsonPOJOBuilder;
<#list schema.fieldObjectList as field>
  <#if field.enumValues?has_content && field.unknownEnumFallback>
import com.fasterxml.jackson.annotation.JsonCreator;
    <#break>
  </#if>
</#list>
import com.fasterxml.jackson.annotation.JsonProperty;
<#list schema.fieldObjectList as field>
  <#if field.enumValues?has_content>
import com.fasterxml.jackson.annotation.JsonValue;
    <#break>
  </#if>
</#list>
import io.swagger.v3.oas.annotations.media.Schema;
<#list schema.importList as import>
import ${import};
</#list>
<#assign visited = "">
<#list schema.fieldObjectList as field>
  <#if (field.restrictions.maxLength?has_content || field.restrictions.minLength?has_content) && !(visited?contains("size"))>
  <#assign visited += "size," />
import ${packageModel}.customvalidator.Size;
  </#if>
  <#if field.restrictions.maximum?has_content>
    <#if field.dataType.baseType?lower_case == "bigdecimal" && !(visited?contains("maxBigDecimal"))>
      <#assign visited += "maxBigDecimal," />
import ${packageModel}.customvalidator.MaxBigDecimal;
    <#elseif field.dataType.baseType?lower_case == "long" && !(visited?contains("maxLong"))>
      <#assign visited += "maxLong," />
import ${packageModel}.customvalidator.MaxLong;
    <#elseif field.dataType.baseType?lower_case == "integer" &&  !(visited?contains("maxInteger"))>
    <#assign visited += "maxInteger," />
import ${packageModel}.customvalidator.MaxInteger;
    <#elseif field.dataType.baseType?lower_case == "float" &&  !(visited?contains("maxFloat"))>
    <#assign visited += "maxFloat," />
import ${packageModel}.customvalidator.MaxFloat;
    <#elseif field.dataType.baseType?lower_case == "double" &&  !(visited?contains("maxDouble"))>
    <#assign visited += "maxDouble," />
import ${packageModel}.customvalidator.MaxDouble;
    </#if>
  </#if>
    <#if  field.restrictions.minimum?has_content>
    <#if field.dataType.baseType?lower_case == "bigdecimal" &&  !(visited?contains("minBigDecimal"))>
    <#assign visited += "minBigDecimal," />
import ${packageModel}.customvalidator.MinBigDecimal;
    <#elseif field.dataType.baseType?lower_case == "long" &&  !(visited?contains("minLong"))>
    <#assign visited += "minLong," />
import ${packageModel}.customvalidator.MinLong;
    <#elseif field.dataType.baseType?lower_case == "integer" &&  !(visited?contains("minInteger"))>
    <#assign visited += "minInteger," />
import ${packageModel}.customvalidator.MinInteger;
    <#elseif field.dataType.baseType?lower_case == "float" &&  !(visited?contains("minFloat"))>
    <#assign visited += "minFloat," />
import ${packageModel}.customvalidator.MinFloat;
    <#elseif field.dataType.baseType?lower_case == "double" &&  !(visited?contains("minDouble"))>
    <#assign visited += "minDouble," />
import ${packageModel}.customvalidator.MinDouble;
    </#if>
    </#if>
    <#if  field.restrictions.maxItems?has_content && !(visited?contains("maxItems"))>
    <#assign visited += "maxItems," />
import ${packageModel}.customvalidator.MaxItems;
    </#if>
    <#if  field.restrictions.minItems?has_content && !(visited?contains("minItems"))>
      <#assign visited += "minItems," />
import ${packageModel}.customvalidator.MinItems;
    </#if>
    <#if  field.restrictions.format?has_content && !(visited?contains("format"))>
      <#assign visited += "format,"  />
import com.fasterxml.jackson.annotation.JsonFormat;
    </#if>
    <#if (field.required || schema.schemaCombinator?has_content && (schema.schemaCombinator == "anyOf" || schema.schemaCombinator == "oneOf")) && !(visited?contains("schemaCombinator"))>
      <#assign visited += "schemaCombinator," />
import ${exceptionPackage}.exception.ModelClassException;
    </#if>
    <#if  field.restrictions.pattern?has_content && !(visited?contains("pattern"))>
      <#assign visited +=  "pattern,"  />
import ${packageModel}.customvalidator.Pattern;
    </#if>
    <#if  field.restrictions.multipleOf?has_content && !(visited?contains("multipleOf"))>
      <#assign visited += "multipleOf,"  />
import ${packageModel}.customvalidator.MultipleOf;
    </#if>
    <#if  field.required?has_content && field.required == true && !(visited?contains("notNull"))>
      <#assign visited += "notNull," />
import ${packageModel}.customvalidator.NotNull;
    </#if>
    <#if field.dataType.containsModel() && !(visited?contains("valid"))>
      <#assign visited += "valid," />
import ${javaEEPackage}.validation.Valid;
    </#if>
    <#if field.restrictions.uniqueItems?has_content && field.restrictions.uniqueItems == true && !(visited?contains("uniqueItems"))>
      <#assign visited += "uniqueItems," />
import ${packageModel}.customvalidator.UniqueItems;
  </#if>
</#list>

@JsonDeserialize(builder = ${schema.className}.${schema.className}Builder.class)
<#if usePactAnnotation>
@PactDslBodyBuilder
</#if>
public class ${schema.className} {

<#list schema.fieldObjectList as field>
  @JsonProperty(value ="${field.baseName?uncap_first}")
  <#if field.restrictions.minimum?has_content && (!field.restrictions.exclusiveMinimum?has_content)>
  <#assign minAnnotation = (calculateMinAnnotation(field.dataType))!"">
  <#if minAnnotation?has_content>
  ${minAnnotation}(minimum = "${field.restrictions.minimum}", exclusive = false)
  </#if>
  </#if>
  <#if field.restrictions.minimum?has_content && field.restrictions.exclusiveMinimum?has_content>
  <#assign minAnnotation = (calculateMinAnnotation(field.dataType))!"">
  <#if minAnnotation?has_content>
  ${minAnnotation}(minimum = "${field.restrictions.minimum}", exclusive = ${field.restrictions.exclusiveMinimum?string})
  </#if>
  </#if>
  <#if field.restrictions.maximum?has_content && (!field.restrictions.exclusiveMaximum?has_content)>
  <#assign maxAnnotation = (calculateMaxAnnotation(field.dataType))!"">
  <#if maxAnnotation?has_content>
  ${maxAnnotation}(maximum = "${field.restrictions.maximum}", exclusive = false)
  </#if>
  </#if>
  <#if field.restrictions.maximum?has_content && field.restrictions.exclusiveMaximum?has_content>
  <#assign maxAnnotation = (calculateMaxAnnotation(field.dataType))!"">
  <#if maxAnnotation?has_content>
  ${maxAnnotation}(maximum = "${field.restrictions.maximum}", exclusive = ${field.restrictions.exclusiveMaximum?string})
  </#if>
  </#if>
  <#if field.dataType.containsModel() && field.dataType.baseType != "array" && field.dataType.baseType != "map">
  @Valid
  </#if>
  <#if field.restrictions.maxItems?has_content>
  @MaxItems(maximum = ${field.restrictions.maxItems?c})
  </#if>
  <#if field.restrictions.minItems?has_content>
  @MinItems(minimum = ${field.restrictions.minItems?c})
  </#if>
  <#if field.restrictions.format?has_content>
  @JsonFormat(shape = JsonFormat.Shape.STRING, pattern = "${field.restrictions.format}")
  </#if>
  <#if field.restrictions.uniqueItems?has_content && field.restrictions.uniqueItems == true>
  @UniqueItems
  </#if>
  <#if field.restrictions.maxLength?has_content && field.restrictions.minLength?has_content>
  @Size(min =${field.restrictions.minLength?c}, max =${field.restrictions.maxLength?c})
  <#elseif field.restrictions.maxLength?has_content && !field.restrictions.minLength?has_content>
  @Size(max =${field.restrictions.maxLength?c}, min =0)
  <#elseif !field.restrictions.maxLength?has_content && field.restrictions.minLength?has_content>
  @Size(max =Integer.MAX_VALUE, min =${field.restrictions.minLength?c})
  </#if>
  <#if field.restrictions.pattern?has_content>
  @Pattern(regex = "${field.restrictions.pattern}")
  </#if>
  <#if field.restrictions.multipleOf?has_content>
  @MultipleOf(multiple = "${field.restrictions.multipleOf}")
  </#if>
  <#if field.required?has_content && field.required == true>
  @NotNull
  </#if>
  <#if field.dataType.baseType == "array">
  private ${requireFinal (field)}${field.dataType.validatedString} ${calculateSafeName (field.fieldName, ";")}
  <#elseif field.dataType.baseType == "map">
  private ${requireFinal (field)}${field.dataType.validatedString} ${calculateSafeName (field.fieldName, ";")}
  <#elseif field.dataType.baseType == "enum">
  private ${requireFinal (field)}${field.fieldName?cap_first} ${calculateSafeName (field.fieldName, ";")}
  public enum ${field.fieldName?cap_first} {
<#assign enumName = field.fieldName?cap_first>
<#assign valueType = field.dataType.innerType?cap_first>
<#assign stringEnum = valueType == "String">
<#assign addUnknown = field.unknownEnumFallback && !field.enumValues?keys?seq_contains("UNKNOWN")>
<#list field.enumValues as key, value>
  <#if key?matches("[0-9].*")>
    ${"_"+key}(${value})<#sep>,
  <#else>
    ${key}(${value})<#sep>,
  </#if>
</#list><#if addUnknown>,
    /** A value the contract does not declare, written back as {@code "UNKNOWN"}<#if !stringEnum>; {@link #getValue()} returns {@code null}</#if>. */
    UNKNOWN(<#if stringEnum>"UNKNOWN"<#else>null</#if>)</#if>;

    private ${valueType} value;

    ${enumName}(${valueType} value) {
      this.value = value;
    }

<#if field.unknownEnumFallback && !stringEnum>
    /** The contract value; {@code null} for {@link #UNKNOWN}. */
    public ${valueType} getValue() {
      return value;
    }

    @JsonValue
    public Object toJsonValue() {
      return this == UNKNOWN ? "UNKNOWN" : value;
    }

    /** Whether this is the constant that values outside the contract resolve to. */
    public boolean isUnknown() {
      return this == UNKNOWN;
    }

    @JsonCreator(mode = JsonCreator.Mode.DELEGATING)
    public static ${enumName} fromValue(Object value) {
      if (value == null) {
        return null;
      }
      final java.math.BigDecimal number;
      try {
        number = new java.math.BigDecimal(value.toString());
      } catch (NumberFormatException e) {
        return UNKNOWN;
      }
      for (${enumName} constant : values()) {
        if (constant.value != null && number.compareTo(new java.math.BigDecimal(constant.value.toString())) == 0) {
          return constant;
        }
      }
      return UNKNOWN;
    }

    @Override
    public String toString() {
      return this == UNKNOWN ? "UNKNOWN" : String.valueOf(value);
    }
<#else>
    @JsonValue
    public ${valueType} getValue() {
      return value;
    }
<#if field.unknownEnumFallback>

    /** Whether this is the constant that values outside the contract resolve to. */
    public boolean isUnknown() {
      return this == UNKNOWN;
    }

    @JsonCreator(mode = JsonCreator.Mode.DELEGATING)
    public static ${enumName} fromValue(String value) {
      if (value == null) {
        return null;
      }
      for (${enumName} constant : values()) {
        if (value.equals(constant.value)) {
          return constant;
        }
      }
      return UNKNOWN;
    }
</#if>

    @Override
    public String toString() {
      return String.valueOf(value);
    }
</#if>
  }
  <#elseif field.dataType.innerType?has_content && field.dataType.baseType == "object">
  private ${requireFinal (field)}${field.dataType.innerType?cap_first} ${calculateSafeName (field.fieldName, ";")}
  <#else>
  private ${requireFinal (field)}${field.dataType} ${calculateSafeName (field.fieldName, ";")}
  </#if>
</#list>

  private ${schema.className}(${schema.className}Builder builder) {
  <#list schema.fieldObjectList as field>
    this.${calculateSafeName (field.fieldName, "")} = builder.${calculateSafeName (field.fieldName, ";")}
  </#list>

  <#list schema.fieldObjectList as field>
    <#if field.required>
    validateRequiredAttributes();
    <#break>
    </#if>
  </#list>
  <#if schema.schemaCombinator == "anyOf" || schema.schemaCombinator == "oneOf">
    validatePartialCombinations();
  </#if>
  }

  public static ${schema.className}.${schema.className}Builder builder() {
    return new ${schema.className}.${schema.className}Builder();
  }

  @JsonPOJOBuilder(buildMethodName = "build", withPrefix = "")
  public static class ${schema.className}Builder {

<#list schema.fieldObjectList as field>
  <#if field.dataType.baseType == "array">
    private ${field.dataType} ${calculateSafeName (field.fieldName, "")} = new ${field.dataType?api.getImplementationTypeString()}();
  <#elseif field.dataType.baseType == "map">
    private ${field.dataType} ${calculateSafeName (field.fieldName, "")} = new ${field.dataType?api.getImplementationTypeString()}();
  <#elseif field.dataType.baseType == "enum">
    private ${field.fieldName?cap_first} ${calculateSafeName (field.fieldName, ";")}
  <#elseif field.dataType.innerType?has_content && field.dataType.baseType == "object">
    private ${field.dataType.innerType?cap_first} ${calculateSafeName (field.fieldName, ";")}
  <#else>
    private ${field.dataType} ${calculateSafeName (field.fieldName, ";", field.constValue)}
  </#if>
</#list>

<#list schema.fieldObjectList as field>
  <#if field.dataType.baseType == "array">
    <#assign propName>${calculateSafeName (field.fieldName, "")}</#assign>
    <#if calculateSafeName (field.fieldName, "") != field.baseName>
    @JsonProperty(value ="${field.baseName?uncap_first}")
    </#if>
    public ${schema.className}.${schema.className}Builder ${propName}(${field.dataType} ${propName}) {
      if (Objects.nonNull(${propName}) && !${propName}.isEmpty()) {
        this.${propName}.addAll(${propName});
      }
      return this;
    }

    <#assign singName>${calculateSingularSafeName (field.fieldName)}</#assign>
    public ${schema.className}.${schema.className}Builder ${singName}(${field.dataType.innerType} ${singName}) {
      if (Objects.nonNull(${singName})) {
        this.${propName}.add(${singName});
      }
      return this;
    }

  <#elseif field.dataType.baseType == "map">
    <#assign propName>${calculateSafeName (field.fieldName, "")}</#assign>
    <#if calculateSafeName (field.fieldName, "") != field.baseName>
    @JsonProperty(value ="${field.baseName?uncap_first}")
    </#if>
    public ${schema.className}.${schema.className}Builder ${propName}(${field.dataType} ${propName}) {
      this.${propName} = ${propName};
      return this;
    }

    public ${schema.className}.${schema.className}Builder ${propName}Value(String key, ${field.dataType.innerType} value) {
      this.${propName}.put(key, value);
      return this;
    }

  <#elseif field.dataType.baseType == "enum">
    <#if calculateSafeName (field.fieldName, "") != field.baseName>
    @JsonProperty(value ="${field.baseName?uncap_first}")
    </#if>
    public ${schema.className}.${schema.className}Builder ${calculateSafeName (field.fieldName, "")}(${field.fieldName?cap_first} ${calculateSafeName (field.fieldName, "")}) {
      this.${calculateSafeName (field.fieldName, "")} = ${calculateSafeName (field.fieldName, ";")}
      return this;
    }

  <#elseif field.dataType.innerType?has_content && field.dataType.baseType == "object">
    <#if calculateSafeName (field.fieldName, "") != field.baseName>
    @JsonProperty(value ="${field.baseName?uncap_first}")
    </#if>
    public ${schema.className}.${schema.className}Builder ${calculateSafeName (field.fieldName, "")}(${field.dataType.innerType?cap_first} ${calculateSafeName (field.fieldName, "")}) {
      this.${calculateSafeName (field.fieldName, "")} = ${calculateSafeName (field.fieldName, ";")}
      return this;
    }

  <#elseif !(hasConstValue (field))>
    <#if calculateSafeName (field.fieldName, "") != field.baseName>
    @JsonProperty(value ="${field.baseName?uncap_first}")
    </#if>
    public ${schema.className}.${schema.className}Builder ${calculateSafeName (field.fieldName, "")}(${field.dataType} ${calculateSafeName (field.fieldName, "")}) {
      this.${calculateSafeName (field.fieldName, "")} = ${calculateSafeName (field.fieldName, ";")}
      return this;
    }

  </#if>
  </#list>
    public ${schema.className} build() {
      ${schema.className} ${calculateSafeName (schema.className?uncap_first, "")} = new ${schema.className}(this);
      return ${calculateSafeName (schema.className?uncap_first, "")};
    }
  }

<#list schema.fieldObjectList as field>
  @Schema(name = "${field.baseName?uncap_first}", required = <#if field.required?has_content && field.required == true>true<#else>false</#if><#if field.description?has_content>, description = "${field.description?j_string}"</#if><#if field.example?has_content>, example = "${field.example?j_string}"</#if><#if field.deprecated>, deprecated = true</#if>)
  <#if field.dataType.baseType == "array">
  public ${field.dataType} get${calculateAccessorSuffix (field.fieldName)}() {
    return ${calculateSafeName (field.fieldName, ";")}
  }
  <#if checkIfShouldSet (field)>
  public void set${calculateAccessorSuffix (field.fieldName)}(${field.dataType} ${calculateSafeName (field.fieldName, "")}) {
    this.${calculateSafeName (field.fieldName, "")} = ${calculateSafeName (field.fieldName, ";")}
  }
  </#if>
  <#elseif field.dataType.baseType == "map">
  public ${field.dataType} get${calculateAccessorSuffix (field.fieldName)}() {
    return ${calculateSafeName (field.fieldName, ";")}
  }
  <#if checkIfShouldSet (field)>
  public void set${calculateAccessorSuffix (field.fieldName)}(${field.dataType} ${calculateSafeName (field.fieldName, "")}) {
    this.${calculateSafeName (field.fieldName, "")} = ${calculateSafeName (field.fieldName, ";")}
  }
  </#if>
  <#elseif field.dataType.baseType == "enum">
  public ${field.fieldName?cap_first} get${calculateAccessorSuffix (field.fieldName)}() {
    return ${calculateSafeName (field.fieldName, ";")}
  }
  <#if checkIfShouldSet (field)>
  public void set${calculateAccessorSuffix (field.fieldName)}(${field.fieldName?cap_first} ${calculateSafeName (field.fieldName, "")}) {
    this.${calculateSafeName (field.fieldName, "")} = ${calculateSafeName (field.fieldName, ";")}
  }
  </#if>
  <#elseif field.dataType.innerType?has_content && field.dataType.baseType == "object">
  public ${field.dataType.innerType?cap_first} get${calculateAccessorSuffix (field.fieldName)}() {
    return ${calculateSafeName (field.fieldName, ";")}
  }
  <#if checkIfShouldSet (field)>
  public void set${calculateAccessorSuffix (field.fieldName)}(${field.dataType.innerType?cap_first} ${calculateSafeName (field.fieldName, "")}) {
    this.${calculateSafeName (field.fieldName, "")} = ${calculateSafeName (field.fieldName, ";")}
  }
  </#if>
  <#else>
  public ${field.dataType} get${calculateAccessorSuffix (field.fieldName)}() {
    return ${calculateSafeName (field.fieldName, ";")}
  }
  <#if checkIfShouldSet (field)>
  public void set${calculateAccessorSuffix (field.fieldName)}(${field.dataType} ${calculateSafeName (field.fieldName, "")}) {
    this.${calculateSafeName (field.fieldName, "")} = ${calculateSafeName (field.fieldName, ";")}
  }
  </#if>
  </#if>

</#list>
  @Override
  public boolean equals(Object o) {
    if (this == o) {
      return true;
    }
    if (o == null || getClass() != o.getClass()) {
      return false;
    }
    ${schema.className} ${calculateSafeName (schema.className?uncap_first, "")} = (${schema.className}) o;
    return <#compress><#list schema.fieldObjectList as field> Objects.equals(this.${calculateSafeName (field.fieldName, "")}, ${calculateSafeName (schema.className?uncap_first, "")}.${calculateSafeName (field.fieldName, "")})<#if field?has_next> && </#if></#list>;</#compress>
  }

  @Override
  public int hashCode() {
    return Objects.hash(<#list schema.fieldObjectList as field>${calculateSafeName (field.fieldName, "")}<#if field?has_next>, </#if></#list>);
  }

  @Override
  public String toString() {
    StringBuilder sb = new StringBuilder();
    sb.append("${schema.className}{");
<#list schema.fieldObjectList as field>
  <#if field_has_next>
    sb.append(" ${field.baseName?uncap_first}:").append(${calculateSafeName (field.fieldName, "")}).append(",");
  <#else>
    sb.append(" ${field.baseName?uncap_first}:").append(${calculateSafeName (field.fieldName, "")});
  </#if>
</#list>
    sb.append("}");
    return sb.toString();
  }

  <#if schema.schemaCombinator == "anyOf" || schema.schemaCombinator == "oneOf">
  private void validatePartialCombinations() {
    boolean satisfiedCondition = false;

<#list schema.fieldObjectList as field>
<#if field == schema.fieldObjectList?first>
     if (Objects.nonNull(this.${calculateSafeName (field.fieldName, "")})) {
<#else>
 else if (Objects.nonNull(this.${calculateSafeName (field.fieldName, "")})) {
</#if>
        satisfiedCondition = true;
      }</#list>

    if (!satisfiedCondition) {
      throw new ModelClassException("${schema.className}");
    }
  }
  </#if>
  <#list schema.fieldObjectList as field>
  <#if field.required>
  private void validateRequiredAttributes() {
    boolean satisfiedCondition = true;

<#list schema.fieldObjectList?filter(f -> f.required) as field>
<#if field?index == 0>
    if (!Objects.nonNull(this.${calculateSafeName (field.fieldName, "")})) {
<#else>
 else if (!Objects.nonNull(this.${calculateSafeName (field.fieldName, "")})) {
</#if>
      satisfiedCondition = false;
    }</#list>

    if (!satisfiedCondition) {
      throw new ModelClassException("${schema.className}");
    }
  }
    <#break>
    </#if>
  </#list>

}
