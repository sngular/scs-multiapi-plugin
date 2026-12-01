package com.sngular.multifileplugin.restclient;

import java.time.LocalDateTime;
import org.springframework.core.io.Resource;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import com.sngular.multifileplugin.restclient.client.ApiRestClient;

import com.sngular.multifileplugin.restclient.model.ApiTestDTO;
import com.sngular.multifileplugin.restclient.model.ApiErrorDTO;
import com.sngular.multifileplugin.restclient.model.ApiTestInfoDTO;

import com.sngular.multifileplugin.restclient.client.auth.Authentication;
import com.sngular.multifileplugin.restclient.client.auth.HttpBasicAuth;

import org.springframework.stereotype.Component;
import org.springframework.core.ParameterizedTypeReference;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.util.LinkedMultiValueMap;
import org.springframework.util.MultiValueMap;
import org.springframework.web.client.RestClientException;
import org.springframework.web.client.HttpClientErrorException;

@Component()
public class TestApi {

  private ApiRestClient apiRestClient;

  private Map<String, Authentication> authenticationsApi;

  private String basePath = "http://localhost:8080/v1";

  /**
   * Builds its own ApiRestClient, sending requests to the contract's first server, and is the constructor Spring uses when the class is a component.
   */
  public TestApi() {
    this.init();
  }

  /**
   * Sends requests through the given client, e.g. one built on the service's configured RestTemplate, to the contract's first server.
   */
  public TestApi(final ApiRestClient apiRestClient) {
    this.apiRestClient = Objects.requireNonNull(apiRestClient, "apiRestClient");
  }

  /**
   * Sends requests through the given client to {@code basePath}. An empty base path sends them relative to the client's own
   * root URI (RestTemplateBuilder.rootUri(...)).
   */
  public TestApi(final ApiRestClient apiRestClient, final String basePath) {
    this(apiRestClient);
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
    this.authenticationsApi.put("BasicAuth", new HttpBasicAuth());
    this.apiRestClient = new ApiRestClient(authenticationsApi);
  }

  /**
   * GET /test: List all available test
   * @return A paged array of tests; (status code 200)
   * @throws RestClientException if an error occurs while attempting to invoke the API
   */
  public ApiTestDTO listTest() throws RestClientException {
    return listTestWithHttpInfo().getBody();
  }

  public ResponseEntity<ApiTestDTO> listTestWithHttpInfo() throws RestClientException {

    Object postBody = null;
    final Map<String, Object> uriVariables = new HashMap<String, Object>();

    final MultiValueMap<String, String> queryParams = new LinkedMultiValueMap<String, String>();
    final HttpHeaders headerParams = new HttpHeaders();
    final MultiValueMap<String, String> cookieParams = new LinkedMultiValueMap<String, String>();
    final MultiValueMap<String, Object> formParams = new LinkedMultiValueMap<String, Object>();

    final String[] localVarAccepts = {"application/json"};
    final List<MediaType> localVarAccept = apiRestClient.selectHeaderAccept(localVarAccepts);
    final String[] localVarContentTypes = {};
    final MediaType localVarContentType = apiRestClient.selectHeaderContentType(localVarContentTypes);

    String[] localVarAuthNames = new String[] {"BasicAuth"};

    ParameterizedTypeReference<ApiTestDTO> localVarReturnType = new ParameterizedTypeReference<ApiTestDTO>() {};
    return apiRestClient.invokeAPI(basePath,"/test", HttpMethod.GET, uriVariables, queryParams, postBody, headerParams, cookieParams, formParams, localVarAccept, localVarContentType, localVarAuthNames, localVarReturnType);
  }

  /**
   * GET /test/{testId}: Info for a specific test
   * @param testId The id of the test to retrieve (required)
   * @param pathVariableDate   (required)
   * @param QueryParamDate   (required)
   * @return Expected response to a valid request; (status code 200)
   * @throws RestClientException if an error occurs while attempting to invoke the API
   */
  public ApiTestInfoDTO showTestById(Integer testId, LocalDateTime pathVariableDate, LocalDateTime QueryParamDate) throws RestClientException {
    return showTestByIdWithHttpInfo(testId, pathVariableDate, QueryParamDate).getBody();
  }

  public ResponseEntity<ApiTestInfoDTO> showTestByIdWithHttpInfo(Integer testId, LocalDateTime pathVariableDate, LocalDateTime QueryParamDate) throws RestClientException {

    Object postBody = null;
    final Map<String, Object> uriVariables = new HashMap<String, Object>();

    uriVariables.put("testId",  testId);
    uriVariables.put("pathVariableDate",  pathVariableDate);
    final MultiValueMap<String, String> queryParams = new LinkedMultiValueMap<String, String>();
    final HttpHeaders headerParams = new HttpHeaders();
    final MultiValueMap<String, String> cookieParams = new LinkedMultiValueMap<String, String>();
    final MultiValueMap<String, Object> formParams = new LinkedMultiValueMap<String, Object>();

    queryParams.putAll(apiRestClient.parameterToMultiValueMap( null, "QueryParamDate", QueryParamDate));
    final String[] localVarAccepts = {"application/json"};
    final List<MediaType> localVarAccept = apiRestClient.selectHeaderAccept(localVarAccepts);
    final String[] localVarContentTypes = {};
    final MediaType localVarContentType = apiRestClient.selectHeaderContentType(localVarContentTypes);

    String[] localVarAuthNames = new String[] {"BasicAuth"};

    ParameterizedTypeReference<ApiTestInfoDTO> localVarReturnType = new ParameterizedTypeReference<ApiTestInfoDTO>() {};
    return apiRestClient.invokeAPI(basePath,"/test/{testId}", HttpMethod.GET, uriVariables, queryParams, postBody, headerParams, cookieParams, formParams, localVarAccept, localVarContentType, localVarAuthNames, localVarReturnType);
  }

  /**
   * DELETE /test/{testId}: Info for a specific test
   * @param testId The id of the test to retrieve (required)
   * @return No content response; (status code 204)
   * @throws RestClientException if an error occurs while attempting to invoke the API
   */
  public void deleteTestById(Integer testId) throws RestClientException {
    deleteTestByIdWithHttpInfo(testId);
  }

  public ResponseEntity<Void> deleteTestByIdWithHttpInfo(Integer testId) throws RestClientException {

    Object postBody = null;
    final Map<String, Object> uriVariables = new HashMap<String, Object>();

    uriVariables.put("testId",  testId);
    final MultiValueMap<String, String> queryParams = new LinkedMultiValueMap<String, String>();
    final HttpHeaders headerParams = new HttpHeaders();
    final MultiValueMap<String, String> cookieParams = new LinkedMultiValueMap<String, String>();
    final MultiValueMap<String, Object> formParams = new LinkedMultiValueMap<String, Object>();

    final String[] localVarAccepts = {"application/json"};
    final List<MediaType> localVarAccept = apiRestClient.selectHeaderAccept(localVarAccepts);
    final String[] localVarContentTypes = {};
    final MediaType localVarContentType = apiRestClient.selectHeaderContentType(localVarContentTypes);

    String[] localVarAuthNames = new String[] {"BasicAuth"};

    ParameterizedTypeReference<Void> localVarReturnType = new ParameterizedTypeReference<Void>() {};
    return apiRestClient.invokeAPI(basePath,"/test/{testId}", HttpMethod.DELETE, uriVariables, queryParams, postBody, headerParams, cookieParams, formParams, localVarAccept, localVarContentType, localVarAuthNames, localVarReturnType);
  }

  /**
   * GET /test/{testId}/pdf: Download a test as PDF
   * @param testId The id of the test (required)
   * @return The test as a PDF document; (status code 200)
   * @throws RestClientException if an error occurs while attempting to invoke the API
   */
  public Resource downloadTestPdf(String testId) throws RestClientException {
    return downloadTestPdfWithHttpInfo(testId).getBody();
  }

  public ResponseEntity<Resource> downloadTestPdfWithHttpInfo(String testId) throws RestClientException {

    Object postBody = null;
    final Map<String, Object> uriVariables = new HashMap<String, Object>();

    uriVariables.put("testId",  testId);
    final MultiValueMap<String, String> queryParams = new LinkedMultiValueMap<String, String>();
    final HttpHeaders headerParams = new HttpHeaders();
    final MultiValueMap<String, String> cookieParams = new LinkedMultiValueMap<String, String>();
    final MultiValueMap<String, Object> formParams = new LinkedMultiValueMap<String, Object>();

    final String[] localVarAccepts = {"application/pdf"};
    final List<MediaType> localVarAccept = apiRestClient.selectHeaderAccept(localVarAccepts);
    final String[] localVarContentTypes = {};
    final MediaType localVarContentType = apiRestClient.selectHeaderContentType(localVarContentTypes);

    String[] localVarAuthNames = new String[] {"BasicAuth"};

    ParameterizedTypeReference<Resource> localVarReturnType = new ParameterizedTypeReference<Resource>() {};
    return apiRestClient.invokeAPI(basePath,"/test/{testId}/pdf", HttpMethod.GET, uriVariables, queryParams, postBody, headerParams, cookieParams, formParams, localVarAccept, localVarContentType, localVarAuthNames, localVarReturnType);
  }

}