<#ftl output_format="plainText">
<#-- Request arguments: one per part for a multipart body, whose parts are sent as form parameters, or the body object otherwise. -->
<#function requestArgDecls operation>
  <#local args = []>
  <#list operation.requestObjects as request>
    <#if request.inlineMultipart>
      <#list request.contentObjects[0].schemaObject.fieldObjectList as part><#local args = args + ["${part.dataType} ${part.fieldName}"]></#list>
    <#elseif request.streaming>
      <#local args = args + ["Flux<${request.contentObjects[0].dataType}> ${request.contentObjects[0].dataType?api.getVariableNameString()}"]>
    <#else>
      <#list request.contentObjects as content><#local args = args + ["${content.dataType} ${content.dataType?api.getVariableNameString()}"]></#list>
    </#if>
  </#list>
  <#return args?join(", ")>
</#function>
<#function requestArgNames operation>
  <#local args = []>
  <#list operation.requestObjects as request>
    <#if request.inlineMultipart>
      <#list request.contentObjects[0].schemaObject.fieldObjectList as part><#local args = args + [part.fieldName]></#list>
    <#else>
      <#list request.contentObjects as content><#local args = args + [content.dataType?api.getVariableNameString()]></#list>
    </#if>
  </#list>
  <#return args?join(", ")>
</#function>
<#function isMultipart operation>
  <#return operation.requestObjects?has_content && operation.requestObjects[0].inlineMultipart>
</#function>
package <#if packageApi??>${packageApi}<#elseif package??> ${package}</#if>;

<#assign imports=[]>
<#assign model_imports=[]>
<#list pathObjects as path>
  <#list path.operationObjects as operation>
    <#list operation.requestObjects?filter(request -> !request.inlineMultipart) as request>
      <#list request.contentObjects as content>
        <#if content.importName?? && (!imports?seq_contains(content.importName)) && (!model_imports?seq_contains(content.importName))>
          <#if (!checkBasicTypes?seq_contains(content.importName))>
            <#if (!content.importName?contains("java."))>
              <#assign model_imports = model_imports+[content.importName]>
            <#else>
              <#assign imports = imports+[content.importName]>
            </#if>
          </#if>
        </#if>
      </#list>
    </#list>
    <#list operation.responseObjects as response>
      <#list response.contentObjects as content>
        <#if content.importName?? && (!imports?seq_contains(content.importName)) && (!model_imports?seq_contains(content.importName))>
          <#if (!checkBasicTypes?seq_contains(content.importName))>
            <#if (!content.importName?contains("java."))>
              <#assign model_imports = model_imports+[content.importName]>
            <#else>
              <#assign imports = imports+[content.importName]>
            </#if>
          </#if>
        </#if>
      </#list>
    </#list>
    <#list operation.parameterObjects as parameter>
      <#if parameter.importName?? && (!imports?seq_contains(parameter.importName)) && (!model_imports?seq_contains(parameter.importName))>
        <#if (!checkBasicTypes?seq_contains(parameter.importName))>
          <#if (!parameter.importName?contains("java."))>
            <#assign model_imports = model_imports+[parameter.importName]>
          <#else>
            <#assign imports = imports+[parameter.importName]>
          </#if>
        </#if>
      </#if>
    </#list>
  </#list>
</#list>
<#list imports as import>
import ${import};
</#list>
<#assign useMultipartFile = false>
<#list pathObjects as path><#list path.operationObjects as operation><#list operation.requestObjects?filter(request -> request.inlineMultipart) as request><#list request.contentObjects[0].schemaObject.fieldObjectList as part><#if part.dataType.containsType("MultipartFile")><#assign useMultipartFile = true></#if></#list></#list></#list></#list>
<#if useMultipartFile>
import org.springframework.web.multipart.MultipartFile;
</#if>
<#assign needsResource = false>
<#list pathObjects as path><#list path.operationObjects as operation><#list operation.requestObjects + operation.responseObjects as reqres><#list reqres.contentObjects as content><#if content.dataType.containsType("resource")><#assign needsResource = true></#if></#list></#list></#list></#list>
<#if needsResource>
import org.springframework.core.io.Resource;
</#if>
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import ${packageClient}.ApiWebClient;
<#list model_imports as import>
import <#if packageModel??>${packageModel}<#elseif package??>${package}</#if>.${import};
</#list>

import ${packageAuth}.Authentication;
<#if authObject.securityRequirements?has_content>
  <#list authObject.securityRequirements as authSecurity>
import ${packageAuth}.${authSecurity?cap_first};
  </#list>
</#if>

import org.springframework.core.ParameterizedTypeReference;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.util.LinkedMultiValueMap;
import org.springframework.util.MultiValueMap;
import org.springframework.web.reactive.function.client.WebClient.ResponseSpec;
import org.springframework.web.reactive.function.client.WebClientResponseException;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

public class ${className?cap_first}Api {

  private ApiWebClient apiWebClient;

  private Map<String, Authentication> authenticationsApi;

  private String basePath = "${pathObjects[0].globalObject.url!""}";

  /**
   * Builds its own ApiWebClient, sending requests to the contract's first server.
   */
  public ${className?cap_first}Api() {
    this.init();
  }

  /**
   * Sends requests through the given client, e.g. one built on the service's configured WebClient, to the contract's first server.
   */
  public ${className?cap_first}Api(final ApiWebClient apiWebClient) {
    this.apiWebClient = Objects.requireNonNull(apiWebClient, "apiWebClient");
  }

  /**
   * Sends requests through the given client to {@code basePath}. An empty base path sends them relative to the client's own
   * base URL (WebClient.Builder.baseUrl(...)).
   */
  public ${className?cap_first}Api(final ApiWebClient apiWebClient, final String basePath) {
    this(apiWebClient);
    this.basePath = basePath;
  }

  public String getBasePath() {
    return basePath;
  }

  public void setBasePath(final String basePath) {
    this.basePath = basePath;
  }

  protected void init() {
    this.authenticationsApi = new HashMap<String, Authentication>();
    <#if authObject.securityRequirements?has_content>
      <#list authObject.securityRequirements as authSecurity>
        <#if pathObjects[0].globalObject.authSchemas?has_content>
          <#list pathObjects[0].globalObject.authSchemas as authSchema>
            <#if authSecurity == authSchema.type>
    this.authenticationsApi.put("${authSchema.name}", new ${authSchema.type?cap_first}(<#if authSchema.type == "HttpBearerAuth">"${authSchema.bearerSchema}"<#elseif authSchema.type == "ApiKeyAuth">"${authSchema.apiKeyPlace}", "${authSchema.apiKeyParam}"</#if>));
            </#if>
          </#list>
        </#if>
      </#list>
    </#if>
    this.apiWebClient = new ApiWebClient(authenticationsApi);
  }

  <#list pathObjects as path>
    <#list path.operationObjects as operation>
  /**
   * ${operation.operationType} ${path.pathName}: <#if operation.summary?has_content>${operation.summary}<#else>""</#if>
  <#if operation.responseObjects?has_content>
  <#if operation.parameterObjects?has_content>
   * <#list operation.parameterObjects as parameter>@param ${parameter.variableName} ${parameter.description!""} ${parameter.required?c}</#list>
  </#if>
  <#if path.parameterObjects?has_content>
   * <#list path.parameterObjects as parameter>@param ${parameter.variableName} ${parameter.description!""} ${parameter.required?c}</#list>
  </#if>
  <#if operation.requestObjects?has_content>
   * <#list operation.requestObjects as request><#if request.inlineMultipart><#list request.contentObjects[0].schemaObject.fieldObjectList as part>@param ${part.fieldName} multipart part "${part.baseName}" </#list><#else><#list request.contentObjects as content>@param ${content.dataType?api.getVariableNameString()}<#if content?has_next>, </#if></#list>${request.description! ""}<#if request.required == true> (required)</#if></#if></#list>
  </#if>
   * @return<#list operation.responseObjects as response><#if response.responseName != "default"> ${response.description}; (status code ${response.responseName})</#if></#list>
  </#if>
   * @throws WebClientResponseException if an error occurs while attempting to invoke the API
   */
  private ResponseSpec ${operation.operationId}RequestCreation(<@compress single_line=true>
  <#if operation.parameterObjects?has_content><#list operation.parameterObjects as parameter> ${parameter.dataType} ${parameter.variableName}<#if parameter?has_next || operation.requestObjects?has_content>,</#if></#list></#if><#if path.parameterObjects?has_content><#list path.parameterObjects as parameter> ${parameter.dataType} ${parameter.variableName}<#if parameter?has_next || operation.requestObjects?has_content>,</#if></#list></#if>
  <#if operation.requestObjects?has_content>${requestArgDecls(operation)}</#if></@compress>) throws WebClientResponseException {
    Object postBody = <#if operation.requestObjects?has_content && !isMultipart(operation)>${operation.requestObjects[0].contentObjects[0].dataType?api.getVariableNameString()}<#else>null</#if>;
    <#if operation.requestObjects?has_content && !isMultipart(operation) && operation.requestObjects[0].required>
    if (${operation.requestObjects[0].contentObjects[0].dataType?api.getVariableNameString()} == null) {
    throw new WebClientResponseException("Missing the required parameter ''${operation.requestObjects[0].contentObjects[0].dataType?api.getVariableNameString()}'' when calling ${operation.operationId}", HttpStatus.BAD_REQUEST.value(), HttpStatus.BAD_REQUEST.getReasonPhrase(), null, null, null);
  }
    </#if>
    final Map<String, Object> pathParams = new HashMap<String, Object>();

    <#if operation.parameterObjects?has_content>
      <#list operation.parameterObjects as parameter>
        <#if parameter.in == "path">
    pathParams.put("${parameter.name}", <#if parameter.isCollection == true> apiWebClient.collectionPathParameterToString(ApiWebClient.CollectionFormat.valueOf("csv".toUpperCase()), ${parameter.variableName})<#else> ${parameter.variableName}</#if>);
        </#if>
      </#list>
    </#if>
    <#if path.parameterObjects?has_content>
      <#list path.parameterObjects as parameter>
        <#if parameter.in == "path">
    pathParams.put("${parameter.name}", <#if parameter.isCollection == true> apiWebClient.collectionPathParameterToString(ApiWebClient.CollectionFormat.valueOf("csv".toUpperCase()), ${parameter.variableName})<#else> ${parameter.variableName}</#if>);
        </#if>
      </#list>
    </#if>
    final MultiValueMap<String, String> queryParams = new LinkedMultiValueMap<String, String>();
    final HttpHeaders headerParams = new HttpHeaders();
    final MultiValueMap<String, String> cookieParams = new LinkedMultiValueMap<String, String>();
    final MultiValueMap<String, Object> formParams = new LinkedMultiValueMap<String, Object>();
    <#if isMultipart(operation)>
      <#list operation.requestObjects[0].contentObjects[0].schemaObject.fieldObjectList as part>
    apiWebClient.addFormPart(formParams, "${part.baseName}", ${part.fieldName});
      </#list>
    </#if>
    <#if operation.parameterObjects?has_content>
      <#list operation.parameterObjects as parameter>
        <#if parameter.in == "query">

    <#if parameter.dataType.baseType == "object" && parameter.dataType.innerType??>queryParams.putAll(apiWebClient.objectToQueryParams("${parameter.effectiveStyle}", ${parameter.effectiveExplode?c}, "${parameter.name}", ${parameter.variableName}));<#else>queryParams.putAll(apiWebClient.parameterToMultiValueMap(<#if parameter.isCollection == true> ApiWebClient.CollectionFormat.${parameter.collectionFormat}<#else> null</#if>, "${parameter.name}", ${parameter.variableName}));</#if>

        </#if>
      </#list>
    </#if>
    <#if path.parameterObjects?has_content>
      <#list path.parameterObjects as parameter>
        <#if parameter.in == "query">

    <#if parameter.dataType.baseType == "object" && parameter.dataType.innerType??>queryParams.putAll(apiWebClient.objectToQueryParams("${parameter.effectiveStyle}", ${parameter.effectiveExplode?c}, "${parameter.name}", ${parameter.variableName}));<#else>queryParams.putAll(apiWebClient.parameterToMultiValueMap(<#if parameter.isCollection == true> ApiWebClient.CollectionFormat.${parameter.collectionFormat}<#else> null</#if>, "${parameter.name}", ${parameter.variableName}));</#if>

        </#if>
      </#list>
    </#if>
    <#if operation.parameterObjects?has_content>
      <#list operation.parameterObjects as parameter>
        <#if parameter.in == "header">
    if (${parameter.variableName} != null) {
      headerParams.add("${parameter.name}", apiWebClient.parameterToString(${parameter.variableName}));
    }
        </#if>
      </#list>
    </#if>
    <#if path.parameterObjects?has_content>
      <#list path.parameterObjects as parameter>
        <#if parameter.in == "header">
    if (${parameter.variableName} != null) {
      headerParams.add("${parameter.name}", apiWebClient.parameterToString(${parameter.variableName}));
    }
        </#if>
      </#list>
    </#if>
    <#if operation.parameterObjects?has_content>
      <#list operation.parameterObjects as parameter>
        <#if parameter.in == "cookie">

    cookieParams.putAll(apiWebClient.parameterToMultiValueMap(<#if parameter.isCollection == true> ApiWebClient.CollectionFormat.${parameter.collectionFormat}<#else> null</#if>, "${parameter.name}", ${parameter.variableName}));
        </#if>
      </#list>
    </#if>
    <#if path.parameterObjects?has_content>
      <#list path.parameterObjects as parameter>
        <#if parameter.in == "cookie">

    cookieParams.putAll(apiWebClient.parameterToMultiValueMap(<#if parameter.isCollection == true> ApiWebClient.CollectionFormat.${parameter.collectionFormat}<#else> null</#if>, "${parameter.name}", ${parameter.variableName}));
        </#if>
      </#list>
    </#if>
    final String[] localVarAccepts = {<#compress><#if operation.streamingResponse>"${operation.streamingMediaType}"<#elseif operation.produces?has_content>
      <#list operation.produces as produce>"${produce}"<#if produce?has_next>, </#if></#list>
      </#if></#compress>};
    final List<MediaType> localVarAccept = apiWebClient.selectHeaderAccept(localVarAccepts);
    final String[] localVarContentTypes = {<#compress>
      <#if operation.consumes?has_content>
      <#list operation.consumes as consume>"${consume}"<#if consume?has_next>, </#if></#list>
      </#if></#compress>};
    final MediaType localVarContentType = apiWebClient.selectHeaderContentType(localVarContentTypes);

    String[] localVarAuthNames = new String[] {<#compress>
    <#if operation.securities?has_content>
    <#list operation.securities as security>"${security}"<#if security?has_next>, </#if></#list>
    </#if></#compress>};

    <#if operation.streamingResponse>
    ParameterizedTypeReference<${operation.streamingItemType}> localVarReturnType = new ParameterizedTypeReference<${operation.streamingItemType}>() {};
    <#elseif operation.responseObjects[0].contentObjects[0]??>
    ParameterizedTypeReference<${operation.responseObjects[0].contentObjects[0].dataType}> localVarReturnType = new ParameterizedTypeReference<${operation.responseObjects[0].contentObjects[0].dataType}>() {};
    <#else>
    ParameterizedTypeReference<Void> localVarReturnType = new ParameterizedTypeReference<Void>() {};
    </#if>
    return apiWebClient.invokeAPI(basePath,"${path.pathName}", <#if operation.customMethod>HttpMethod.valueOf("${operation.operationType}")<#else>HttpMethod.${operation.operationType}</#if>, pathParams, queryParams, postBody, headerParams, cookieParams, formParams, localVarAccept, localVarContentType, localVarAuthNames, localVarReturnType);

  }

  /**
   * ${operation.operationType} ${path.pathName}<#if operation.summary?has_content>: ${operation.summary}</#if>
  <#if operation.responseObjects?has_content>
  <#if operation.parameterObjects?has_content>
   <#list operation.parameterObjects as parameter>
   * @param ${parameter.variableName} ${parameter.description!""} <#if parameter.required == true>(required)</#if>
   </#list>
  </#if>
  <#if path.parameterObjects?has_content>
<#list operation.parameterObjects as parameter>
  * @param ${parameter.variableName} ${parameter.description!""} <#if parameter.required == true>(required)</#if>
</#list>
  </#if>
  <#if operation.requestObjects?has_content>
<#list operation.requestObjects as request>
   * @param <#if request.inlineMultipart><#list request.contentObjects[0].schemaObject.fieldObjectList as part>${part.fieldName} <#if part?has_next>, </#if></#list> multipart parts<#else><#list request.contentObjects as content>${content.dataType?api.getVariableNameString()} <#if content?has_next>, </#if></#list> ${request.description! ""}<#if request.required == true> (required)</#if></#if>
</#list>
  </#if>
   * @return<#list operation.responseObjects as response><#if response.responseName != "default"> ${response.description}; (status code ${response.responseName})</#if></#list>
  </#if>
   * @throws WebClientResponseException if an error occurs while attempting to invoke the API
   */
  public <@compress single_line=true><#if operation.streamingResponse>Flux<${operation.streamingItemType}><#elseif operation.responseObjects[0].contentObjects[0]??>
  <#if operation.responseObjects[0].contentObjects[0].dataType.baseType == "array" || operation.responseObjects[0].contentObjects[0].dataType.baseType == "map">
  Flux<${operation.responseObjects[0].contentObjects[0].dataType.innerType}><#else>Mono<${operation.responseObjects[0].contentObjects[0].dataType}></#if>
  <#else>Mono<Void></#if></@compress> ${operation.operationId}(<@compress single_line=true>
  <#if operation.parameterObjects?has_content><#list operation.parameterObjects as parameter>${parameter.dataType} ${parameter.variableName}<#if parameter?has_next || operation.requestObjects?has_content>, </#if></#list></#if><#if path.parameterObjects?has_content><#list path.parameterObjects as parameter>${parameter.dataType} ${parameter.variableName}<#if parameter?has_next || operation.requestObjects?has_content>, </#if></#list></#if>
  <#if operation.requestObjects?has_content>${requestArgDecls(operation)}</#if></@compress>) throws WebClientResponseException {
  <#if operation.streamingResponse>
    ParameterizedTypeReference<${operation.streamingItemType}> localVarReturnType = new ParameterizedTypeReference<${operation.streamingItemType}>() {};
  <#elseif operation.responseObjects[0].contentObjects[0]??>
    <#if operation.responseObjects[0].contentObjects[0].dataType.baseType == "array" || operation.responseObjects[0].contentObjects[0].dataType.baseType == "map">
    ParameterizedTypeReference<${operation.responseObjects[0].contentObjects[0].dataType.innerType}> localVarReturnType = new ParameterizedTypeReference<${operation.responseObjects[0].contentObjects[0].dataType.innerType}>() {};
    <#else>
    ParameterizedTypeReference<${operation.responseObjects[0].contentObjects[0].dataType}> localVarReturnType = new ParameterizedTypeReference<${operation.responseObjects[0].contentObjects[0].dataType}>() {};
    </#if>
  <#else>
    ParameterizedTypeReference<Void> localVarReturnType = new ParameterizedTypeReference<Void>() {};
  </#if>
    return ${operation.operationId}RequestCreation(<@compress single_line=true>
      <#if operation.parameterObjects?has_content><#list operation.parameterObjects as parameter> ${parameter.variableName}<#if parameter?has_next || operation.requestObjects?has_content>,</#if></#list></#if><#if path.parameterObjects?has_content><#list path.parameterObjects as parameter> ${parameter.variableName}<#if parameter?has_next || operation.requestObjects?has_content>,</#if></#list> </#if>
      <#if operation.requestObjects?has_content>${requestArgNames(operation)}</#if>
      </@compress>).<#if operation.streamingResponse || operation.responseObjects[0].contentObjects[0]?? && (operation.responseObjects[0].contentObjects[0].dataType.baseType == "array" || operation.responseObjects[0].contentObjects[0].dataType.baseType == "map")>bodyToFlux<#else>bodyToMono</#if>(localVarReturnType);
  }

  public <@compress single_line=true><#if operation.streamingResponse> Mono<ResponseEntity<Flux<${operation.streamingItemType}>>><#elseif operation.responseObjects[0].contentObjects[0]??> <#if operation.responseObjects[0].contentObjects[0].dataType.baseType == "map"> Flux<ResponseEntity<${operation.responseObjects[0].contentObjects[0].dataType.innerType}>> <#else> Mono<ResponseEntity<${operation.responseObjects[0].contentObjects[0].dataType}>></#if>
  <#else> Mono<ResponseEntity<Void>></#if></@compress> ${operation.operationId}WithHttpInfo(<@compress single_line=true>
  <#if operation.parameterObjects?has_content><#list operation.parameterObjects as parameter> ${parameter.dataType} ${parameter.variableName}<#if parameter?has_next || operation.requestObjects?has_content>, </#if></#list></#if><#if path.parameterObjects?has_content><#list path.parameterObjects as parameter> ${parameter.dataType} ${parameter.variableName}<#if parameter?has_next || operation.requestObjects?has_content>, </#if></#list></#if>
  <#if operation.requestObjects?has_content>${requestArgDecls(operation)}</#if></@compress>) throws WebClientResponseException {
    <#if operation.streamingResponse>
    ParameterizedTypeReference<${operation.streamingItemType}> localVarReturnType = new ParameterizedTypeReference<${operation.streamingItemType}>() {};
    <#elseif operation.responseObjects[0].contentObjects[0]??>
      <#if operation.responseObjects[0].contentObjects[0].dataType.baseType == "array" || operation.responseObjects[0].contentObjects[0].dataType.baseType == "map">
    ParameterizedTypeReference<${operation.responseObjects[0].contentObjects[0].dataType.innerType}> localVarReturnType = new ParameterizedTypeReference<${operation.responseObjects[0].contentObjects[0].dataType.innerType}>() {};
      <#else>
    ParameterizedTypeReference<${operation.responseObjects[0].contentObjects[0].dataType}> localVarReturnType = new ParameterizedTypeReference<${operation.responseObjects[0].contentObjects[0].dataType}>() {};
      </#if>
    <#else>
    ParameterizedTypeReference<Void> localVarReturnType = new ParameterizedTypeReference<Void>() {};
    </#if>
    return ${operation.operationId}RequestCreation(<@compress single_line=true>
    <#if operation.parameterObjects?has_content><#list operation.parameterObjects as parameter> ${parameter.variableName}<#if parameter?has_next || operation.requestObjects?has_content>,</#if></#list> </#if><#if path.parameterObjects?has_content><#list path.parameterObjects as parameter> ${parameter.variableName}<#if parameter?has_next || operation.requestObjects?has_content>,</#if></#list> </#if>

    <#if operation.requestObjects?has_content>${requestArgNames(operation)}</#if>
    </@compress>).<#if operation.streamingResponse>toEntityFlux<#elseif operation.responseObjects[0].contentObjects[0]?? && (operation.responseObjects[0].contentObjects[0].dataType.baseType == "array" || operation.responseObjects[0].contentObjects[0].dataType.baseType == "map")>toEntityList<#else>toEntity</#if>(localVarReturnType);
  }

    </#list>
  </#list>
}