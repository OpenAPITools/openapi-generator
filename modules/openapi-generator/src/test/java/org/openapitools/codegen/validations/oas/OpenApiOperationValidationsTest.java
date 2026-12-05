package org.openapitools.codegen.validations.oas;

import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.PathItem;
import io.swagger.v3.oas.models.media.Content;
import io.swagger.v3.oas.models.media.MediaType;
import io.swagger.v3.oas.models.parameters.RequestBody;
import org.apache.commons.lang3.StringUtils;
import org.openapitools.codegen.validation.Invalid;
import org.openapitools.codegen.validation.ValidationResult;
import org.testng.Assert;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.util.List;
import java.util.stream.Collectors;

public class OpenApiOperationValidationsTest {
    @DataProvider(name = "getOrHeadWithBodyExpectations")
    public Object[][] getOrHeadWithBodyExpectations() {
        return new Object[][]{
                /* method */ /* operationId */ /* ref */ /* content */ /* triggers warning */
                {PathItem.HttpMethod.GET, "opWithRef", "#/components/schemas/Animal", null, true},
                {PathItem.HttpMethod.GET, "opWithContent", null, new Content().addMediaType("a", new MediaType()), true},
                {PathItem.HttpMethod.GET, "opWithoutRefOrContent", null, null, false},
                {PathItem.HttpMethod.HEAD, "opWithRef", "#/components/schemas/Animal", null, true},
                {PathItem.HttpMethod.HEAD, "opWithContent", null, new Content().addMediaType("a", new MediaType()), true},
                {PathItem.HttpMethod.HEAD, "opWithoutRefOrContent", null, null, false},
                {PathItem.HttpMethod.POST, "opWithRef", "#/components/schemas/Animal", null, false},
                {PathItem.HttpMethod.POST, "opWithContent", null, new Content().addMediaType("a", new MediaType()), false},
                {PathItem.HttpMethod.POST, "opWithoutRefOrContent", null, null, false}
        };
    }

    @Test(dataProvider = "getOrHeadWithBodyExpectations")
    public void testGetOrHeadWithBody(PathItem.HttpMethod method, String operationId, String ref, Content content, boolean shouldTriggerFailure) {
        RuleConfiguration config = new RuleConfiguration();
        config.setEnableRecommendations(true);
        OpenApiOperationValidations validator = new OpenApiOperationValidations(config);

        Operation op = new Operation().operationId(operationId);
        RequestBody body = new RequestBody();
        if (StringUtils.isNotEmpty(ref) || content != null) {
            body.$ref(ref);
            body.content(content);

            op.setRequestBody(body);
        }

        ValidationResult result = validator.validate(new OperationWrapper(null, op, method));
        Assert.assertNotNull(result.getWarnings());

        List<Invalid> warnings = result.getWarnings().stream()
                .filter(invalid -> "API GET/HEAD defined with request body".equals(invalid.getRule().getDescription()))
                .collect(Collectors.toList());

        Assert.assertNotNull(warnings);
        if (shouldTriggerFailure) {
            Assert.assertEquals(warnings.size(), 1, "Expected warnings to include recommendation.");
        } else {
            Assert.assertEquals(warnings.size(), 0, "Expected warnings not to include recommendation.");
        }
    }

    @Test
    public void testCaseVariantWireMethodsStayUnclassified() {
        // wire method names are case-sensitive: an additionalOperations
        // key such as "get" is a distinct wire method from the fixed GET
        // field, so it must not resolve to PathItem.HttpMethod.GET and
        // must not trigger the GET/HEAD-with-body recommendation
        RuleConfiguration config = new RuleConfiguration();
        config.setEnableRecommendations(true);
        OpenApiOperationValidations validator = new OpenApiOperationValidations(config);

        Operation op = new Operation().operationId("lowerGet");
        op.setRequestBody(new RequestBody()
                .content(new Content().addMediaType("a", new MediaType())));

        OperationWrapper wrapper = new OperationWrapper(null, op, "get");
        Assert.assertNull(wrapper.getHttpMethod(),
                "\"get\" is not the fixed GET wire method");
        Assert.assertEquals(wrapper.getHttpMethodName(), "get",
                "the declared wire name is still reported verbatim");
        ValidationResult result = validator.validate(wrapper);
        long warnings = result.getWarnings().stream()
                .filter(invalid -> "API GET/HEAD defined with request body".equals(invalid.getRule().getDescription()))
                .count();
        Assert.assertEquals(warnings, 0,
                "a case-variant wire method must not trigger the GET/HEAD-with-body recommendation");

        // the exact wire name still resolves and warns as before
        OperationWrapper fixed = new OperationWrapper(null, op, "GET");
        Assert.assertEquals(fixed.getHttpMethod(), PathItem.HttpMethod.GET);
        long fixedWarnings = validator.validate(fixed).getWarnings().stream()
                .filter(invalid -> "API GET/HEAD defined with request body".equals(invalid.getRule().getDescription()))
                .count();
        Assert.assertEquals(fixedWarnings, 1);

        // names with no enum constant stay unclassified, as before
        Assert.assertNull(new OperationWrapper(null, op, "QUERY").getHttpMethod());
        Assert.assertNull(new OperationWrapper(null, op, "GeT").getHttpMethod());
    }

    @Test(dataProvider = "getOrHeadWithBodyExpectations")
    public void testGetOrHeadWithBodyWithDisabledRecommendations(PathItem.HttpMethod method, String operationId, String ref, Content content, boolean shouldTriggerFailure) {
        RuleConfiguration config = new RuleConfiguration();
        config.setEnableRecommendations(false);
        OpenApiOperationValidations validator = new OpenApiOperationValidations(config);

        Operation op = new Operation().operationId(operationId);
        RequestBody body = new RequestBody();
        if (StringUtils.isNotEmpty(ref) || content != null) {
            body.$ref(ref);
            body.content(content);

            op.setRequestBody(body);
        }

        ValidationResult result = validator.validate(new OperationWrapper(null, op, method));
        Assert.assertNotNull(result.getWarnings());

        List<Invalid> warnings = result.getWarnings().stream()
                .filter(invalid -> "API GET/HEAD defined with request body".equals(invalid.getRule().getDescription()))
                .collect(Collectors.toList());

        Assert.assertNotNull(warnings);
        Assert.assertEquals(warnings.size(), 0, "Expected warnings not to include recommendation.");
    }

    @Test(dataProvider = "getOrHeadWithBodyExpectations")
    public void testGetOrHeadWithBodyWithDisabledRule(PathItem.HttpMethod method, String operationId, String ref, Content content, boolean shouldTriggerFailure) {
        RuleConfiguration config = new RuleConfiguration();
        config.setEnableApiRequestUriWithBodyRecommendation(false);
        OpenApiOperationValidations validator = new OpenApiOperationValidations(config);

        Operation op = new Operation().operationId(operationId);
        RequestBody body = new RequestBody();
        if (StringUtils.isNotEmpty(ref) || content != null) {
            body.$ref(ref);
            body.content(content);

            op.setRequestBody(body);
        }

        ValidationResult result = validator.validate(new OperationWrapper(null, op, method));
        Assert.assertNotNull(result.getWarnings());

        List<Invalid> warnings = result.getWarnings().stream()
                .filter(invalid -> "API GET/HEAD defined with request body".equals(invalid.getRule().getDescription()))
                .collect(Collectors.toList());

        Assert.assertNotNull(warnings);
        Assert.assertEquals(warnings.size(), 0, "Expected warnings not to include recommendation.");
    }
}
