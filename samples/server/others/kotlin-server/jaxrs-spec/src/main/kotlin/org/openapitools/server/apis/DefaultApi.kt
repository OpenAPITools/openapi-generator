package org.openapitools.server.apis;


import javax.ws.rs.*
import javax.ws.rs.core.Response


import java.io.InputStream



@Path("/test/parameters/{path_default}/{path_nullable}")
@javax.annotation.Generated(value = arrayOf("org.openapitools.codegen.languages.KotlinServerCodegen"), comments = "Generator version: 7.29.0-SNAPSHOT")
class DefaultApi {

    @GET
    suspend fun findPetsByStatus(@PathParam("path_default") pathDefault: kotlin.String,@PathParam("path_nullable") pathNullable: kotlin.String,@QueryParam("query_default") @DefaultValue("available") queryDefault: kotlin.String,@QueryParam("query_default_enum") @DefaultValue("B") queryDefaultEnum: kotlin.String,@QueryParam("query_default_int") @DefaultValue("3") queryDefaultInt: java.math.BigDecimal,@HeaderParam("header_default")  @DefaultValue("available") headerDefault: kotlin.String,@HeaderParam("header_default_enum")  @DefaultValue("B") headerDefaultEnum: kotlin.String,@HeaderParam("header_default_int")  @DefaultValue("3") headerDefaultInt: java.math.BigDecimal,@CookieParam("cookie_default") @DefaultValue("available") cookieDefault: kotlin.String,@CookieParam("cookie_default_enum") @DefaultValue("B") cookieDefaultEnum: kotlin.String,@CookieParam("cookie_default_int") @DefaultValue("3") cookieDefaultInt: java.math.BigDecimal,@QueryParam("query_nullable") queryNullable: kotlin.String? = null,@HeaderParam("header_nullable")  headerNullable: kotlin.String? = null,@CookieParam("cookie_nullable") cookieNullable: kotlin.String? = null,@QueryParam("\$query-\$dollar-sign") dollarQueryDollarDollarSign: kotlin.String? = null): Response {
        return Response.ok().entity("magic!").build();
    }
}
