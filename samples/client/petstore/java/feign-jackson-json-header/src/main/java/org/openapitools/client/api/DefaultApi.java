package org.openapitools.client.api;

import org.openapitools.client.ApiClient;
import org.openapitools.client.EncodingUtils;
import org.openapitools.client.model.ApiResponse;

import org.openapitools.client.model.HeaderArg;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import feign.*;

@javax.annotation.Generated(value = "org.openapitools.codegen.languages.JavaClientCodegen", comments = "Generator version: 7.29.0-SNAPSHOT")
public interface DefaultApi extends ApiClient.Api {


  /**
   * 
   * 
   * @param xJsonArray  (required)
   */
  @RequestLine("GET /array")
  @Headers({
    "Accept: application/json",
    "X-Json-Array: {xJsonArray}"
  })
  void getArray(@Param(value="xJsonArray", expander=ApiClient.JsonHeaderParamExpander.class) @javax.annotation.Nonnull List<HeaderArg> xJsonArray);

  /**
   * 
   * Similar to <code>getArray</code> but it also returns the http response headers .
   * 
   * @param xJsonArray  (required)
   */
  @RequestLine("GET /array")
  @Headers({
    "Accept: application/json",
    "X-Json-Array: {xJsonArray}"
  })
  ApiResponse<Void> getArrayWithHttpInfo(@Param(value="xJsonArray", expander=ApiClient.JsonHeaderParamExpander.class) @javax.annotation.Nonnull List<HeaderArg> xJsonArray);



  /**
   * 
   * 
   * @param xJsonArg  (required)
   * @param xPlain  (optional)
   */
  @RequestLine("GET /metadata")
  @Headers({
    "Accept: application/json",
    "X-Json-Arg: {xJsonArg}",
    
    "X-Plain: {xPlain}"
  })
  void getMetadata(@Param(value="xJsonArg", expander=ApiClient.JsonHeaderParamExpander.class) @javax.annotation.Nonnull HeaderArg xJsonArg, @Param("xPlain") @javax.annotation.Nullable String xPlain);

  /**
   * 
   * Similar to <code>getMetadata</code> but it also returns the http response headers .
   * 
   * @param xJsonArg  (required)
   * @param xPlain  (optional)
   */
  @RequestLine("GET /metadata")
  @Headers({
    "Accept: application/json",
    "X-Json-Arg: {xJsonArg}",
    
    "X-Plain: {xPlain}"
  })
  ApiResponse<Void> getMetadataWithHttpInfo(@Param(value="xJsonArg", expander=ApiClient.JsonHeaderParamExpander.class) @javax.annotation.Nonnull HeaderArg xJsonArg, @Param("xPlain") @javax.annotation.Nullable String xPlain);


}
