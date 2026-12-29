# PetApi

All URIs are relative to *http://localhost*

| Method | HTTP request | Description |
|------------- | ------------- | -------------|
| [**addPet**](PetApi.md#addPet) | **POST** /pets |  |
| [**deletePet**](PetApi.md#deletePet) | **DELETE** /pets/{id} |  |
| [**downloadPhoto**](PetApi.md#downloadPhoto) | **GET** /photo |  |
| [**getPetById**](PetApi.md#getPetById) | **GET** /pets/{id} |  |
| [**updateName**](PetApi.md#updateName) | **POST** /name |  |
| [**uploadNamedPhoto**](PetApi.md#uploadNamedPhoto) | **POST** /photo |  |
| [**uploadPhoto**](PetApi.md#uploadPhoto) | **PUT** /photo |  |



## addPet

> `CompletableFuture<Pet>` addPet(pet)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.*;
import org.openapitools.client.api.PetApi;
import java.io.File;
import java.util.*;

public class Example {
    public static void main(String[] args) throws Exception {
        ApiClient defaultClient = new ApiClient();
        defaultClient.setBasePath("http://localhost");

        PetApi apiInstance = new PetApi(defaultClient);
        Pet pet = new Pet(); // Pet | 
        try (ApiClient client = defaultClient) {
            apiInstance.addPet(pet)
                .whenComplete((result, error) -> {
                    if (error != null) {
                        error.printStackTrace();
                    } else {
                        System.out.println(result);
                    }
                }).join();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **pet** | [**Pet**](Pet.md)|  | |

### Return type
The operation returns a `CompletableFuture` for the following response body.
Use `addPetWithHttpInfo` to include the status and headers in a `CompletableFuture<ApiResponse<Pet>>`.

[**Pet**](Pet.md)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: application/json
- **Accept**: application/json


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **201** | Created |  -  |


## deletePet

> `CompletableFuture<Void>` deletePet(id)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.*;
import org.openapitools.client.api.PetApi;
import java.io.File;
import java.util.*;

public class Example {
    public static void main(String[] args) throws Exception {
        ApiClient defaultClient = new ApiClient();
        defaultClient.setBasePath("http://localhost");

        PetApi apiInstance = new PetApi(defaultClient);
        Long id = 56L; // Long | 
        try (ApiClient client = defaultClient) {
            apiInstance.deletePet(id)
                .whenComplete((result, error) -> {
                    if (error != null) {
                        error.printStackTrace();
                    } else {
                        System.out.println(result);
                    }
                }).join();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **id** | **Long**|  | |

### Return type
The operation returns a `CompletableFuture` for the following response body.
Use `deletePetWithHttpInfo` to include the status and headers in a `CompletableFuture<ApiResponse<Void>>`.

null (empty response body)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: Not defined


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Deleted |  -  |


## downloadPhoto

> `CompletableFuture<File>` downloadPhoto()



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.*;
import org.openapitools.client.api.PetApi;
import java.io.File;
import java.util.*;

public class Example {
    public static void main(String[] args) throws Exception {
        ApiClient defaultClient = new ApiClient();
        defaultClient.setBasePath("http://localhost");

        PetApi apiInstance = new PetApi(defaultClient);
        try (ApiClient client = defaultClient) {
            apiInstance.downloadPhoto()
                .whenComplete((result, error) -> {
                    if (error != null) {
                        error.printStackTrace();
                    } else {
                        System.out.println(result);
                    }
                }).join();
        }
    }
}
```

### Parameters

This endpoint does not need any parameter.

### Return type
The operation returns a `CompletableFuture` for the following response body.
Use `downloadPhotoWithHttpInfo` to include the status and headers in a `CompletableFuture<ApiResponse<File>>`.

[**File**](File.md)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: application/octet-stream


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | Image file |  -  |


## getPetById

> `CompletableFuture<Pet>` getPetById(id)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.*;
import org.openapitools.client.api.PetApi;
import java.io.File;
import java.util.*;

public class Example {
    public static void main(String[] args) throws Exception {
        ApiClient defaultClient = new ApiClient();
        defaultClient.setBasePath("http://localhost");

        PetApi apiInstance = new PetApi(defaultClient);
        Long id = 56L; // Long | 
        try (ApiClient client = defaultClient) {
            apiInstance.getPetById(id)
                .whenComplete((result, error) -> {
                    if (error != null) {
                        error.printStackTrace();
                    } else {
                        System.out.println(result);
                    }
                }).join();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **id** | **Long**|  | |

### Return type
The operation returns a `CompletableFuture` for the following response body.
Use `getPetByIdWithHttpInfo` to include the status and headers in a `CompletableFuture<ApiResponse<Pet>>`.

[**Pet**](Pet.md)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: application/json


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | The requested pet |  -  |


## updateName

> `CompletableFuture<Void>` updateName(name)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.*;
import org.openapitools.client.api.PetApi;
import java.io.File;
import java.util.*;

public class Example {
    public static void main(String[] args) throws Exception {
        ApiClient defaultClient = new ApiClient();
        defaultClient.setBasePath("http://localhost");

        PetApi apiInstance = new PetApi(defaultClient);
        String name = "name_example"; // String | 
        try (ApiClient client = defaultClient) {
            apiInstance.updateName(name)
                .whenComplete((result, error) -> {
                    if (error != null) {
                        error.printStackTrace();
                    } else {
                        System.out.println(result);
                    }
                }).join();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **name** | **String**|  | |

### Return type
The operation returns a `CompletableFuture` for the following response body.
Use `updateNameWithHttpInfo` to include the status and headers in a `CompletableFuture<ApiResponse<Void>>`.

null (empty response body)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: application/x-www-form-urlencoded
- **Accept**: Not defined


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Updated |  -  |


## uploadNamedPhoto

> `CompletableFuture<Void>` uploadNamedPhoto(name, photo)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.*;
import org.openapitools.client.api.PetApi;
import java.io.File;
import java.util.*;

public class Example {
    public static void main(String[] args) throws Exception {
        ApiClient defaultClient = new ApiClient();
        defaultClient.setBasePath("http://localhost");

        PetApi apiInstance = new PetApi(defaultClient);
        String name = "name_example"; // String | 
        File photo = new File("/path/to/file"); // File | 
        try (ApiClient client = defaultClient) {
            apiInstance.uploadNamedPhoto(name, photo)
                .whenComplete((result, error) -> {
                    if (error != null) {
                        error.printStackTrace();
                    } else {
                        System.out.println(result);
                    }
                }).join();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **name** | **String**|  | |
| **photo** | **File**|  | |

### Return type
The operation returns a `CompletableFuture` for the following response body.
Use `uploadNamedPhotoWithHttpInfo` to include the status and headers in a `CompletableFuture<ApiResponse<Void>>`.

null (empty response body)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: multipart/form-data
- **Accept**: Not defined


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **204** | Uploaded |  -  |


## uploadPhoto

> `CompletableFuture<Void>` uploadPhoto(body)



### Example

```java
// Import classes:
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.Configuration;
import org.openapitools.client.model.*;
import org.openapitools.client.api.PetApi;
import java.io.File;
import java.util.*;

public class Example {
    public static void main(String[] args) throws Exception {
        ApiClient defaultClient = new ApiClient();
        defaultClient.setBasePath("http://localhost");

        PetApi apiInstance = new PetApi(defaultClient);
        File body = new File("/path/to/file"); // File | 
        try (ApiClient client = defaultClient) {
            apiInstance.uploadPhoto(body)
                .whenComplete((result, error) -> {
                    if (error != null) {
                        error.printStackTrace();
                    } else {
                        System.out.println(result);
                    }
                }).join();
        }
    }
}
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **body** | **File**|  | |

### Return type
The operation returns a `CompletableFuture` for the following response body.
Use `uploadPhotoWithHttpInfo` to include the status and headers in a `CompletableFuture<ApiResponse<Void>>`.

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

