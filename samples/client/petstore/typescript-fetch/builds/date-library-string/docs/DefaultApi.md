# DefaultApi

All URIs are relative to *http://localhost*

| Method | HTTP request | Description |
|------------- | ------------- | -------------|
| [**createEvent**](DefaultApi.md#createevent) | **POST** /events |  |
| [**getLastUpdate**](DefaultApi.md#getlastupdate) | **GET** /events/lastUpdate |  |
| [**getNextEventDate**](DefaultApi.md#getnexteventdate) | **GET** /events/nextDate |  |
| [**listBlackoutDates**](DefaultApi.md#listblackoutdates) | **GET** /events/blackoutDates |  |
| [**listEventDates**](DefaultApi.md#listeventdates) | **GET** /events/dates |  |
| [**listEvents**](DefaultApi.md#listevents) | **GET** /events/{onDate} |  |
| [**listUpdatesByVenue**](DefaultApi.md#listupdatesbyvenue) | **GET** /events/updatesByVenue |  |



## createEvent

> Event createEvent(startsOn, createdAt)



### Example

```ts
import {
  Configuration,
  DefaultApi,
} from '@openapitools/typescript-fetch-petstore';
import type { CreateEventRequest } from '@openapitools/typescript-fetch-petstore';

async function example() {
  console.log("🚀 Testing @openapitools/typescript-fetch-petstore SDK...");
  const api = new DefaultApi();

  const body = {
    // string
    startsOn: 2013-10-20,
    // string (optional)
    createdAt: 2013-10-20T19:20:30+01:00,
  } satisfies CreateEventRequest;

  try {
    const data = await api.createEvent(body);
    console.log(data);
  } catch (error) {
    console.error(error);
  }
}

// Run the test
example().catch(console.error);
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **startsOn** | `string` |  | [Defaults to `undefined`] |
| **createdAt** | `string` |  | [Optional] [Defaults to `undefined`] |

### Return type

[**Event**](Event.md)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: `application/x-www-form-urlencoded`
- **Accept**: `application/json`


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | the created event |  -  |

[[Back to top]](#) [[Back to API list]](../README.md#api-endpoints) [[Back to Model list]](../README.md#models) [[Back to README]](../README.md)


## getLastUpdate

> string getLastUpdate()



### Example

```ts
import {
  Configuration,
  DefaultApi,
} from '@openapitools/typescript-fetch-petstore';
import type { GetLastUpdateRequest } from '@openapitools/typescript-fetch-petstore';

async function example() {
  console.log("🚀 Testing @openapitools/typescript-fetch-petstore SDK...");
  const api = new DefaultApi();

  try {
    const data = await api.getLastUpdate();
    console.log(data);
  } catch (error) {
    console.error(error);
  }
}

// Run the test
example().catch(console.error);
```

### Parameters

This endpoint does not need any parameter.

### Return type

**string**

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: `application/json`


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | a bare date-time |  -  |

[[Back to top]](#) [[Back to API list]](../README.md#api-endpoints) [[Back to Model list]](../README.md#models) [[Back to README]](../README.md)


## getNextEventDate

> string getNextEventDate()



### Example

```ts
import {
  Configuration,
  DefaultApi,
} from '@openapitools/typescript-fetch-petstore';
import type { GetNextEventDateRequest } from '@openapitools/typescript-fetch-petstore';

async function example() {
  console.log("🚀 Testing @openapitools/typescript-fetch-petstore SDK...");
  const api = new DefaultApi();

  try {
    const data = await api.getNextEventDate();
    console.log(data);
  } catch (error) {
    console.error(error);
  }
}

// Run the test
example().catch(console.error);
```

### Parameters

This endpoint does not need any parameter.

### Return type

**string**

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: `application/json`


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | a bare date |  -  |

[[Back to top]](#) [[Back to API list]](../README.md#api-endpoints) [[Back to Model list]](../README.md#models) [[Back to README]](../README.md)


## listBlackoutDates

> Set&lt;string&gt; listBlackoutDates()



### Example

```ts
import {
  Configuration,
  DefaultApi,
} from '@openapitools/typescript-fetch-petstore';
import type { ListBlackoutDatesRequest } from '@openapitools/typescript-fetch-petstore';

async function example() {
  console.log("🚀 Testing @openapitools/typescript-fetch-petstore SDK...");
  const api = new DefaultApi();

  try {
    const data = await api.listBlackoutDates();
    console.log(data);
  } catch (error) {
    console.error(error);
  }
}

// Run the test
example().catch(console.error);
```

### Parameters

This endpoint does not need any parameter.

### Return type

**Set<string>**

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: `application/json`


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | a set of dates |  -  |

[[Back to top]](#) [[Back to API list]](../README.md#api-endpoints) [[Back to Model list]](../README.md#models) [[Back to README]](../README.md)


## listEventDates

> Array&lt;string&gt; listEventDates()



### Example

```ts
import {
  Configuration,
  DefaultApi,
} from '@openapitools/typescript-fetch-petstore';
import type { ListEventDatesRequest } from '@openapitools/typescript-fetch-petstore';

async function example() {
  console.log("🚀 Testing @openapitools/typescript-fetch-petstore SDK...");
  const api = new DefaultApi();

  try {
    const data = await api.listEventDates();
    console.log(data);
  } catch (error) {
    console.error(error);
  }
}

// Run the test
example().catch(console.error);
```

### Parameters

This endpoint does not need any parameter.

### Return type

**Array<string>**

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: `application/json`, `text/csv`


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | an array of dates, or a file with one date per line |  -  |

[[Back to top]](#) [[Back to API list]](../README.md#api-endpoints) [[Back to Model list]](../README.md#models) [[Back to README]](../README.md)


## listEvents

> Array&lt;Event&gt; listEvents(onDate, from, updatedSince)



### Example

```ts
import {
  Configuration,
  DefaultApi,
} from '@openapitools/typescript-fetch-petstore';
import type { ListEventsRequest } from '@openapitools/typescript-fetch-petstore';

async function example() {
  console.log("🚀 Testing @openapitools/typescript-fetch-petstore SDK...");
  const api = new DefaultApi();

  const body = {
    // string
    onDate: 2013-10-20,
    // string (optional)
    from: 2013-10-20,
    // string (optional)
    updatedSince: 2013-10-20T19:20:30+01:00,
  } satisfies ListEventsRequest;

  try {
    const data = await api.listEvents(body);
    console.log(data);
  } catch (error) {
    console.error(error);
  }
}

// Run the test
example().catch(console.error);
```

### Parameters


| Name | Type | Description  | Notes |
|------------- | ------------- | ------------- | -------------|
| **onDate** | `string` |  | [Defaults to `undefined`] |
| **from** | `string` |  | [Optional] [Defaults to `undefined`] |
| **updatedSince** | `string` |  | [Optional] [Defaults to `undefined`] |

### Return type

[**Array&lt;Event&gt;**](Event.md)

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: `application/json`


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | matching events |  -  |

[[Back to top]](#) [[Back to API list]](../README.md#api-endpoints) [[Back to Model list]](../README.md#models) [[Back to README]](../README.md)


## listUpdatesByVenue

> { [key: string]: Set&lt;string&gt;; } listUpdatesByVenue()



### Example

```ts
import {
  Configuration,
  DefaultApi,
} from '@openapitools/typescript-fetch-petstore';
import type { ListUpdatesByVenueRequest } from '@openapitools/typescript-fetch-petstore';

async function example() {
  console.log("🚀 Testing @openapitools/typescript-fetch-petstore SDK...");
  const api = new DefaultApi();

  try {
    const data = await api.listUpdatesByVenue();
    console.log(data);
  } catch (error) {
    console.error(error);
  }
}

// Run the test
example().catch(console.error);
```

### Parameters

This endpoint does not need any parameter.

### Return type

**{ [key: string]: Set<string>; }**

### Authorization

No authorization required

### HTTP request headers

- **Content-Type**: Not defined
- **Accept**: `application/json`


### HTTP response details
| Status code | Description | Response headers |
|-------------|-------------|------------------|
| **200** | a map of sets of date-times |  -  |

[[Back to top]](#) [[Back to API list]](../README.md#api-endpoints) [[Back to Model list]](../README.md#models) [[Back to README]](../README.md)

