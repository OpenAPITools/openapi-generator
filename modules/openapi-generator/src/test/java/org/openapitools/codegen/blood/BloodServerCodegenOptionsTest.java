package org.openapitools.codegen.blood;

import org.openapitools.codegen.AbstractOptionsTest;
import org.openapitools.codegen.CodegenConfig;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.languages.BloodServerCodegen;
import org.openapitools.codegen.options.BloodServerCodegenOptionsProvider;
import org.testng.Assert;

import static org.mockito.Mockito.mock;

public class BloodServerCodegenOptionsTest extends AbstractOptionsTest {
    private BloodServerCodegen codegen = mock(BloodServerCodegen.class, mockSettings);

    public BloodServerCodegenOptionsTest() {
        super(new BloodServerCodegenOptionsProvider());
    }

    @Override
    protected CodegenConfig getCodegenConfig() {
        return codegen;
    }

    @Override
    protected void verifyOptions() {
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.PACKAGE_NAME),
                BloodServerCodegenOptionsProvider.PACKAGE_NAME_VALUE);
    }
}
