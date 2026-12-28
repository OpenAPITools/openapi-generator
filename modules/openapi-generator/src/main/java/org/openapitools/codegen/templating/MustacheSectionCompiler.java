package org.openapitools.codegen.templating;

import com.samskivert.mustache.Mustache;

/**
 * Checks only text and numbers for {@code emptyStringIsFalse}. jmustache converts every section value to text for this
 * option, which can take gigabytes for the models and operations of a large specification.
 */
class MustacheSectionCompiler extends Mustache.Compiler {

    MustacheSectionCompiler(Mustache.Compiler compiler) {
        super(compiler.standardsMode, compiler.strictSections, compiler.nullValue, compiler.missingIsNull,
                compiler.emptyStringIsFalse, compiler.zeroIsFalse, compiler.formatter, compiler.escaper,
                compiler.loader, compiler.collector, compiler.delims);
    }

    @Override
    public boolean isFalsey(Object value) {
        return (value instanceof CharSequence || value instanceof Number) && super.isFalsey(value);
    }
}
