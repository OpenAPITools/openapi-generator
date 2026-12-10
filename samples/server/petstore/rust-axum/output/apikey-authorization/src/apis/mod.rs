pub mod payments;

#[allow(dead_code)]
#[derive(Debug, Eq, PartialEq)]
pub enum Authorization {
    Authorized,
    Forbidden,
}

pub mod event {
    /// Request details filled in by the generated server code, passed to [`super::EventDispatcher::dispatch`].
    #[derive(Debug, Clone)]
    pub struct EventContext {
        /// When the server started handling the request.
        pub timestamp: chrono::DateTime<chrono::Utc>,
        /// Value of [`super::EventDispatcher::service_name`].
        pub service: std::borrow::Cow<'static, str>,
        /// Operation id of the handled request.
        pub action: &'static str,
        /// Status code of the response.
        pub status_code: http::StatusCode,
        /// Time spent handling the request.
        pub latency: std::time::Duration,
    }

    /// Optional ready-made event using conventional keys.
    /// Use it with `type Event = event::convention::MapEvent;`.
    #[allow(dead_code)]
    pub mod convention {
        pub const EVENT_SERVICE: &str = "_service_";
        pub const EVENT_ACTOR: &str = "_actor_";
        pub const EVENT_ACTION: &str = "_action_";
        pub const EVENT_RESOURCE_TYPE: &str = "_resource_type_";
        pub const EVENT_RESOURCE: &str = "_resource_";
        pub const EVENT_STATUS_CODE: &str = "_status_code_";
        pub const EVENT_LATENCY_SECS: &str = "_latency_secs_";
        pub const EVENT_TIMESTAMP: &str = "timestamp";

        /// Anything to be recorded.
        pub type MapEvent = std::collections::HashMap<String, String>;

        /// Records the request details of `ctx` into `event` under the conventional keys.
        pub fn apply_context(event: &mut MapEvent, ctx: &super::EventContext) {
            event.insert(EVENT_TIMESTAMP.to_string(), format!("{:?}", ctx.timestamp));
            event.insert(EVENT_SERVICE.to_string(), ctx.service.to_string());
            event.insert(EVENT_ACTION.to_string(), ctx.action.to_string());
            event.insert(
                EVENT_STATUS_CODE.to_string(),
                ctx.status_code.as_u16().to_string(),
            );
            event.insert(
                EVENT_LATENCY_SECS.to_string(),
                format!("{:.6}", ctx.latency.as_secs_f64()),
            );
        }
    }
}

/// Analytic event dispatcher.
#[async_trait::async_trait]
pub trait EventDispatcher {
    /// Anything to be recorded: created with `Default` for each request and filled in by the handler.
    type Event: Default + Send + 'static;

    /// Name of the service, passed on in [`event::EventContext::service`].
    fn service_name(&self) -> std::borrow::Cow<'static, str>;

    /// Called once the handler has produced a response.
    #[allow(unused_variables)]
    async fn dispatch(&self, event: Self::Event, ctx: event::EventContext) {}
}

/// API Key Authentication - Header.
#[async_trait::async_trait]
pub trait ApiKeyAuthHeader {
    type Claims;

    /// Extracting Claims from Header. Return None if the Claims are invalid.
    async fn extract_claims_from_header(
        &self,
        headers: &axum::http::header::HeaderMap,
        key: &str,
    ) -> Option<Self::Claims>;
}

/// Cookie Authentication.
#[async_trait::async_trait]
pub trait CookieAuthentication {
    type Claims;

    /// Extracting Claims from Cookie. Return None if the Claims are invalid.
    async fn extract_claims_from_cookie(
        &self,
        cookies: &axum_extra::extract::CookieJar,
        key: &str,
    ) -> Option<Self::Claims>;
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum BasicAuthKind {
    Basic,
    Bearer,
}

/// API Key Authentication - Authentication Header.
/// For `Basic token` and `Bearer token`
#[async_trait::async_trait]
pub trait ApiAuthBasic {
    type Claims;

    /// Extracting Claims from Header. Return None if the Claims are invalid.
    async fn extract_claims_from_auth_header(
        &self,
        kind: BasicAuthKind,
        headers: &axum::http::header::HeaderMap,
        key: &str,
    ) -> Option<Self::Claims>;
}

// Error handler for unhandled errors.
#[async_trait::async_trait]
pub trait ErrorHandler<E: std::fmt::Debug + Send + Sync + 'static = ()> {
    #[allow(unused_variables)]
    #[tracing::instrument(skip_all)]
    async fn handle_error(
        &self,
        method: &::http::Method,
        host: &headers::Host,
        cookies: &axum_extra::extract::CookieJar,
        error: E,
    ) -> Result<axum::response::Response, http::StatusCode> {
        tracing::error!("Unhandled error: {:?}", error);
        axum::response::Response::builder()
            .status(http::StatusCode::INTERNAL_SERVER_ERROR)
            .body(axum::body::Body::empty())
            .map_err(|_| http::StatusCode::INTERNAL_SERVER_ERROR)
    }
}
