# DefaultApi

All URIs are relative to *http://localhost*

| Method | HTTP request | Description |
|------------- | ------------- | -------------|
| [**arrayHeader**](DefaultApi.md#arrayHeader) | **POST** /array |  |
| [**arrayHeaderWithHttpInfo**](DefaultApi.md#arrayHeaderWithHttpInfo) | **POST** /array |  |
| [**download**](DefaultApi.md#download) | **POST** /download |  |
| [**downloadWithHttpInfo**](DefaultApi.md#downloadWithHttpInfo) | **POST** /download |  |
| [**jsonBody**](DefaultApi.md#jsonBody) | **POST** /json |  |
| [**jsonBodyWithHttpInfo**](DefaultApi.md#jsonBodyWithHttpInfo) | **POST** /json |  |
| [**optionalUpload**](DefaultApi.md#optionalUpload) | **POST** /optional-upload |  |
| [**optionalUploadWithHttpInfo**](DefaultApi.md#optionalUploadWithHttpInfo) | **POST** /optional-upload |  |
| [**textBody**](DefaultApi.md#textBody) | **POST** /text |  |
| [**textBodyWithHttpInfo**](DefaultApi.md#textBodyWithHttpInfo) | **POST** /text |  |
| [**upload**](DefaultApi.md#upload) | **POST** /upload |  |
| [**uploadWithHttpInfo**](DefaultApi.md#uploadWithHttpInfo) | **POST** /upload |  |



## arrayHeader

> void arrayHeader(xJsonArray)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import java.io.File;
import org.openapitools.client.model.HeaderArg;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        List<HeaderArg> xJsonArray = Arrays.asList(); // List<HeaderArg> | 
        try {
            apiInstance.arrayHeader(xJsonArray);
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#arrayHeader");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Reason: " + e.getResponseBody());
            System.err.println("Response headers: " + e.getResponseHeaders());
            e.printStackTrace();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **xJsonArray** | [**List&lt;HeaderArg&gt;**](HeaderArg.md)|  | |

### Return type


null (empty response body)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: Not defined

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Accepted |  -  |

## arrayHeaderWithHttpInfo

> ApiResponse<Void> arrayHeaderWithHttpInfo(xJsonArray)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.ApiResponse;
import org.openapitools.client.Configuration;
import java.io.File;
import org.openapitools.client.model.HeaderArg;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        List<HeaderArg> xJsonArray = Arrays.asList(); // List<HeaderArg> | 
        try {
            ApiResponse<Void> response = apiInstance.arrayHeaderWithHttpInfo(xJsonArray);
            System.out.println("Status code: " + response.getStatusCode());
            System.out.println("Response headers: " + response.getHeaders());
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#arrayHeader");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Response headers: " + e.getResponseHeaders());
            System.err.println("Reason: " + e.getResponseBody());
            e.printStackTrace();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **xJsonArray** | [**List&lt;HeaderArg&gt;**](HeaderArg.md)|  | |

### Return type


ApiResponse<Void>

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: Not defined

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Accepted |  -  |


## download

> File download(xJsonArg)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import java.io.File;
import org.openapitools.client.model.HeaderArg;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        HeaderArg xJsonArg = new HeaderArg(); // HeaderArg | 
        try {
            File result = apiInstance.download(xJsonArg);
            System.out.println(result);
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#download");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Reason: " + e.getResponseBody());
            System.err.println("Response headers: " + e.getResponseHeaders());
            e.printStackTrace();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **xJsonArg** | [**HeaderArg**](.md)|  | |

### Return type

[**File**](File.md)


### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: application/octet-stream

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | Binary content |  -  |

## downloadWithHttpInfo

> ApiResponse<File> downloadWithHttpInfo(xJsonArg)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.ApiResponse;
import org.openapitools.client.Configuration;
import java.io.File;
import org.openapitools.client.model.HeaderArg;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        HeaderArg xJsonArg = new HeaderArg(); // HeaderArg | 
        try {
            ApiResponse<File> response = apiInstance.downloadWithHttpInfo(xJsonArg);
            System.out.println("Status code: " + response.getStatusCode());
            System.out.println("Response headers: " + response.getHeaders());
            System.out.println("Response body: " + response.getData());
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#download");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Response headers: " + e.getResponseHeaders());
            System.err.println("Reason: " + e.getResponseBody());
            e.printStackTrace();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **xJsonArg** | [**HeaderArg**](.md)|  | |

### Return type

ApiResponse<[**File**](File.md)>


### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: application/octet-stream

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | Binary content |  -  |


## jsonBody

> void jsonBody(headerArg)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import java.io.File;
import org.openapitools.client.model.HeaderArg;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        HeaderArg headerArg = new HeaderArg(); // HeaderArg | 
        try {
            apiInstance.jsonBody(headerArg);
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#jsonBody");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Reason: " + e.getResponseBody());
            System.err.println("Response headers: " + e.getResponseHeaders());
            e.printStackTrace();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **headerArg** | [**HeaderArg**](HeaderArg.md)|  | |

### Return type


null (empty response body)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: application/json
- **Accept**: Not defined

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Accepted |  -  |

## jsonBodyWithHttpInfo

> ApiResponse<Void> jsonBodyWithHttpInfo(headerArg)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.ApiResponse;
import org.openapitools.client.Configuration;
import java.io.File;
import org.openapitools.client.model.HeaderArg;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        HeaderArg headerArg = new HeaderArg(); // HeaderArg | 
        try {
            ApiResponse<Void> response = apiInstance.jsonBodyWithHttpInfo(headerArg);
            System.out.println("Status code: " + response.getStatusCode());
            System.out.println("Response headers: " + response.getHeaders());
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#jsonBody");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Response headers: " + e.getResponseHeaders());
            System.err.println("Reason: " + e.getResponseBody());
            e.printStackTrace();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **headerArg** | [**HeaderArg**](HeaderArg.md)|  | |

### Return type


ApiResponse<Void>

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: application/json
- **Accept**: Not defined

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Accepted |  -  |


## optionalUpload

> void optionalUpload(body)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import java.io.File;
import org.openapitools.client.model.HeaderArg;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        File body = new File("/path/to/file"); // File | 
        try {
            apiInstance.optionalUpload(body);
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#optionalUpload");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Reason: " + e.getResponseBody());
            System.err.println("Response headers: " + e.getResponseHeaders());
            e.printStackTrace();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **body** | **File**|  | [optional] |

### Return type


null (empty response body)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: application/octet-stream
- **Accept**: Not defined

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Uploaded |  -  |

## optionalUploadWithHttpInfo

> ApiResponse<Void> optionalUploadWithHttpInfo(body)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.ApiResponse;
import org.openapitools.client.Configuration;
import java.io.File;
import org.openapitools.client.model.HeaderArg;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        File body = new File("/path/to/file"); // File | 
        try {
            ApiResponse<Void> response = apiInstance.optionalUploadWithHttpInfo(body);
            System.out.println("Status code: " + response.getStatusCode());
            System.out.println("Response headers: " + response.getHeaders());
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#optionalUpload");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Response headers: " + e.getResponseHeaders());
            System.err.println("Reason: " + e.getResponseBody());
            e.printStackTrace();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **body** | **File**|  | [optional] |

### Return type


ApiResponse<Void>

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: application/octet-stream
- **Accept**: Not defined

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Uploaded |  -  |


## textBody

> void textBody(body)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import java.io.File;
import org.openapitools.client.model.HeaderArg;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        String body = "body_example"; // String | 
        try {
            apiInstance.textBody(body);
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#textBody");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Reason: " + e.getResponseBody());
            System.err.println("Response headers: " + e.getResponseHeaders());
            e.printStackTrace();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **body** | **String**|  | |

### Return type


null (empty response body)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: text/plain
- **Accept**: Not defined

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Accepted |  -  |

## textBodyWithHttpInfo

> ApiResponse<Void> textBodyWithHttpInfo(body)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.ApiResponse;
import org.openapitools.client.Configuration;
import java.io.File;
import org.openapitools.client.model.HeaderArg;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        String body = "body_example"; // String | 
        try {
            ApiResponse<Void> response = apiInstance.textBodyWithHttpInfo(body);
            System.out.println("Status code: " + response.getStatusCode());
            System.out.println("Response headers: " + response.getHeaders());
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#textBody");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Response headers: " + e.getResponseHeaders());
            System.err.println("Reason: " + e.getResponseBody());
            e.printStackTrace();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **body** | **String**|  | |

### Return type


ApiResponse<Void>

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: text/plain
- **Accept**: Not defined

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Accepted |  -  |


## upload

> void upload(xPlain, body, xJsonArg, xVendorJson)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import java.io.File;
import org.openapitools.client.model.HeaderArg;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        String xPlain = "xPlain_example"; // String | 
        File body = new File("/path/to/file"); // File | 
        HeaderArg xJsonArg = new HeaderArg(); // HeaderArg | 
        HeaderArg xVendorJson = new HeaderArg(); // HeaderArg | 
        try {
            apiInstance.upload(xPlain, body, xJsonArg, xVendorJson);
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#upload");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Reason: " + e.getResponseBody());
            System.err.println("Response headers: " + e.getResponseHeaders());
            e.printStackTrace();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **xPlain** | **String**|  | |
| **body** | **File**|  | |
| **xJsonArg** | [**HeaderArg**](.md)|  | [optional] |
| **xVendorJson** | [**HeaderArg**](.md)|  | [optional] |

### Return type


null (empty response body)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: application/octet-stream
- **Accept**: Not defined

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Uploaded |  -  |

## uploadWithHttpInfo

> ApiResponse<Void> uploadWithHttpInfo(xPlain, body, xJsonArg, xVendorJson)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.ApiResponse;
import org.openapitools.client.Configuration;
import java.io.File;
import org.openapitools.client.model.HeaderArg;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        String xPlain = "xPlain_example"; // String | 
        File body = new File("/path/to/file"); // File | 
        HeaderArg xJsonArg = new HeaderArg(); // HeaderArg | 
        HeaderArg xVendorJson = new HeaderArg(); // HeaderArg | 
        try {
            ApiResponse<Void> response = apiInstance.uploadWithHttpInfo(xPlain, body, xJsonArg, xVendorJson);
            System.out.println("Status code: " + response.getStatusCode());
            System.out.println("Response headers: " + response.getHeaders());
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#upload");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Response headers: " + e.getResponseHeaders());
            System.err.println("Reason: " + e.getResponseBody());
            e.printStackTrace();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **xPlain** | **String**|  | |
| **body** | **File**|  | |
| **xJsonArg** | [**HeaderArg**](.md)|  | [optional] |
| **xVendorJson** | [**HeaderArg**](.md)|  | [optional] |

### Return type


ApiResponse<Void>

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: application/octet-stream
- **Accept**: Not defined

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Uploaded |  -  |

