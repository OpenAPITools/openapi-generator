# DefaultApi

All URIs are relative to *http://localhost*

| Method | HTTP request | Description |
|------------- | ------------- | -------------|
| [**getCounts**](DefaultApi.md#getCounts) | **GET** /counts |  |
| [**getCountsWithHttpInfo**](DefaultApi.md#getCountsWithHttpInfo) | **GET** /counts |  |
| [**getNumbers**](DefaultApi.md#getNumbers) | **GET** /numbers |  |
| [**getNumbersWithHttpInfo**](DefaultApi.md#getNumbersWithHttpInfo) | **GET** /numbers |  |
| [**getPets**](DefaultApi.md#getPets) | **GET** /pets |  |
| [**getPetsWithHttpInfo**](DefaultApi.md#getPetsWithHttpInfo) | **GET** /pets |  |
| [**getTags**](DefaultApi.md#getTags) | **GET** /tags |  |
| [**getTagsWithHttpInfo**](DefaultApi.md#getTagsWithHttpInfo) | **GET** /tags |  |
| [**postProjects**](DefaultApi.md#postProjects) | **POST** /projects |  |
| [**postProjectsWithHttpInfo**](DefaultApi.md#postProjectsWithHttpInfo) | **POST** /projects |  |



## getCounts

> CountsOrName getCounts()



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.CountsOrName;
import org.openapitools.client.model.Numbers;
import org.openapitools.client.model.PetOrPets;
import org.openapitools.client.model.Projects;
import org.openapitools.client.model.ProjectsRequest;
import org.openapitools.client.model.TagsOrLabel;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        try {
            CountsOrName result = apiInstance.getCounts();
            System.out.println(result);
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#getCounts");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Reason: " + e.getResponseBody());
            System.err.println("Response headers: " + e.getResponseHeaders());
            e.printStackTrace();
        }
    }
}
```

### Parameters

This endpoint does not need any parameter.

### Return type

[**CountsOrName**](CountsOrName.md)


### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: application/json

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | OK |  -  |

## getCountsWithHttpInfo

> ApiResponse<CountsOrName> getCountsWithHttpInfo()



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.ApiResponse;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.CountsOrName;
import org.openapitools.client.model.Numbers;
import org.openapitools.client.model.PetOrPets;
import org.openapitools.client.model.Projects;
import org.openapitools.client.model.ProjectsRequest;
import org.openapitools.client.model.TagsOrLabel;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        try {
            ApiResponse<CountsOrName> response = apiInstance.getCountsWithHttpInfo();
            System.out.println("Status code: " + response.getStatusCode());
            System.out.println("Response headers: " + response.getHeaders());
            System.out.println("Response body: " + response.getData());
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#getCounts");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Response headers: " + e.getResponseHeaders());
            System.err.println("Reason: " + e.getResponseBody());
            e.printStackTrace();
        }
    }
}
```

### Parameters

This endpoint does not need any parameter.

### Return type

ApiResponse<[**CountsOrName**](CountsOrName.md)>


### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: application/json

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | OK |  -  |


## getNumbers

> Numbers getNumbers()



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.CountsOrName;
import org.openapitools.client.model.Numbers;
import org.openapitools.client.model.PetOrPets;
import org.openapitools.client.model.Projects;
import org.openapitools.client.model.ProjectsRequest;
import org.openapitools.client.model.TagsOrLabel;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        try {
            Numbers result = apiInstance.getNumbers();
            System.out.println(result);
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#getNumbers");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Reason: " + e.getResponseBody());
            System.err.println("Response headers: " + e.getResponseHeaders());
            e.printStackTrace();
        }
    }
}
```

### Parameters

This endpoint does not need any parameter.

### Return type

[**Numbers**](Numbers.md)


### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: application/json

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | OK |  -  |

## getNumbersWithHttpInfo

> ApiResponse<Numbers> getNumbersWithHttpInfo()



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.ApiResponse;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.CountsOrName;
import org.openapitools.client.model.Numbers;
import org.openapitools.client.model.PetOrPets;
import org.openapitools.client.model.Projects;
import org.openapitools.client.model.ProjectsRequest;
import org.openapitools.client.model.TagsOrLabel;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        try {
            ApiResponse<Numbers> response = apiInstance.getNumbersWithHttpInfo();
            System.out.println("Status code: " + response.getStatusCode());
            System.out.println("Response headers: " + response.getHeaders());
            System.out.println("Response body: " + response.getData());
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#getNumbers");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Response headers: " + e.getResponseHeaders());
            System.err.println("Reason: " + e.getResponseBody());
            e.printStackTrace();
        }
    }
}
```

### Parameters

This endpoint does not need any parameter.

### Return type

ApiResponse<[**Numbers**](Numbers.md)>


### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: application/json

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | OK |  -  |


## getPets

> PetOrPets getPets()



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.CountsOrName;
import org.openapitools.client.model.Numbers;
import org.openapitools.client.model.PetOrPets;
import org.openapitools.client.model.Projects;
import org.openapitools.client.model.ProjectsRequest;
import org.openapitools.client.model.TagsOrLabel;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        try {
            PetOrPets result = apiInstance.getPets();
            System.out.println(result);
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#getPets");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Reason: " + e.getResponseBody());
            System.err.println("Response headers: " + e.getResponseHeaders());
            e.printStackTrace();
        }
    }
}
```

### Parameters

This endpoint does not need any parameter.

### Return type

[**PetOrPets**](PetOrPets.md)


### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: application/json

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | OK |  -  |

## getPetsWithHttpInfo

> ApiResponse<PetOrPets> getPetsWithHttpInfo()



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.ApiResponse;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.CountsOrName;
import org.openapitools.client.model.Numbers;
import org.openapitools.client.model.PetOrPets;
import org.openapitools.client.model.Projects;
import org.openapitools.client.model.ProjectsRequest;
import org.openapitools.client.model.TagsOrLabel;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        try {
            ApiResponse<PetOrPets> response = apiInstance.getPetsWithHttpInfo();
            System.out.println("Status code: " + response.getStatusCode());
            System.out.println("Response headers: " + response.getHeaders());
            System.out.println("Response body: " + response.getData());
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#getPets");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Response headers: " + e.getResponseHeaders());
            System.err.println("Reason: " + e.getResponseBody());
            e.printStackTrace();
        }
    }
}
```

### Parameters

This endpoint does not need any parameter.

### Return type

ApiResponse<[**PetOrPets**](PetOrPets.md)>


### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: application/json

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | OK |  -  |


## getTags

> TagsOrLabel getTags()



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.CountsOrName;
import org.openapitools.client.model.Numbers;
import org.openapitools.client.model.PetOrPets;
import org.openapitools.client.model.Projects;
import org.openapitools.client.model.ProjectsRequest;
import org.openapitools.client.model.TagsOrLabel;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        try {
            TagsOrLabel result = apiInstance.getTags();
            System.out.println(result);
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#getTags");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Reason: " + e.getResponseBody());
            System.err.println("Response headers: " + e.getResponseHeaders());
            e.printStackTrace();
        }
    }
}
```

### Parameters

This endpoint does not need any parameter.

### Return type

[**TagsOrLabel**](TagsOrLabel.md)


### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: application/json

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | OK |  -  |

## getTagsWithHttpInfo

> ApiResponse<TagsOrLabel> getTagsWithHttpInfo()



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.ApiResponse;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.CountsOrName;
import org.openapitools.client.model.Numbers;
import org.openapitools.client.model.PetOrPets;
import org.openapitools.client.model.Projects;
import org.openapitools.client.model.ProjectsRequest;
import org.openapitools.client.model.TagsOrLabel;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        try {
            ApiResponse<TagsOrLabel> response = apiInstance.getTagsWithHttpInfo();
            System.out.println("Status code: " + response.getStatusCode());
            System.out.println("Response headers: " + response.getHeaders());
            System.out.println("Response body: " + response.getData());
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#getTags");
            System.err.println("Status code: " + e.getCode());
            System.err.println("Response headers: " + e.getResponseHeaders());
            System.err.println("Reason: " + e.getResponseBody());
            e.printStackTrace();
        }
    }
}
```

### Parameters

This endpoint does not need any parameter.

### Return type

ApiResponse<[**TagsOrLabel**](TagsOrLabel.md)>


### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: application/json

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | OK |  -  |


## postProjects

> Projects postProjects(projectsRequest)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.CountsOrName;
import org.openapitools.client.model.Numbers;
import org.openapitools.client.model.PetOrPets;
import org.openapitools.client.model.Projects;
import org.openapitools.client.model.ProjectsRequest;
import org.openapitools.client.model.TagsOrLabel;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        ProjectsRequest projectsRequest = new ProjectsRequest(); // ProjectsRequest | 
        try {
            Projects result = apiInstance.postProjects(projectsRequest);
            System.out.println(result);
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#postProjects");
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
| **projectsRequest** | [**ProjectsRequest**](ProjectsRequest.md)|  | [optional] |

### Return type

[**Projects**](Projects.md)


### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: application/json
- **Accept**: application/json

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | OK |  -  |

## postProjectsWithHttpInfo

> ApiResponse<Projects> postProjectsWithHttpInfo(projectsRequest)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.ApiResponse;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.CountsOrName;
import org.openapitools.client.model.Numbers;
import org.openapitools.client.model.PetOrPets;
import org.openapitools.client.model.Projects;
import org.openapitools.client.model.ProjectsRequest;
import org.openapitools.client.model.TagsOrLabel;
import java.util.*;
import org.openapitools.client.api.DefaultApi;

public class Example {
    public static void main(String[] args) {
        ApiClient defaultClient = Configuration.getDefaultApiClient();
        defaultClient.setBasePath("http://localhost");

        DefaultApi apiInstance = new DefaultApi(defaultClient);
        ProjectsRequest projectsRequest = new ProjectsRequest(); // ProjectsRequest | 
        try {
            ApiResponse<Projects> response = apiInstance.postProjectsWithHttpInfo(projectsRequest);
            System.out.println("Status code: " + response.getStatusCode());
            System.out.println("Response headers: " + response.getHeaders());
            System.out.println("Response body: " + response.getData());
        } catch (ApiException e) {
            System.err.println("Exception when calling DefaultApi#postProjects");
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
| **projectsRequest** | [**ProjectsRequest**](ProjectsRequest.md)|  | [optional] |

### Return type

ApiResponse<[**Projects**](Projects.md)>


### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: application/json
- **Accept**: application/json

### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | OK |  -  |

