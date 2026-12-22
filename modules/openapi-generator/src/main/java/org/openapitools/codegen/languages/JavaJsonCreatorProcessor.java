/*
 * Copyright 2018 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     https://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.openapitools.codegen.languages;

import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.media.Schema;
import org.apache.commons.lang3.StringUtils;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.CodegenModel;
import org.openapitools.codegen.CodegenProperty;
import org.openapitools.codegen.utils.ModelUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.*;
import java.util.function.Predicate;
import java.util.stream.Collectors;

/**
 * Prepares the models for the {@code @JsonCreator} constructor which the Java {@code native} library
 * generates when {@code generateJsonCreator} is enabled. Jackson only rejects a missing property if it
 * is a required parameter of such a constructor.
 * <p>
 * Models which are generated as records ({@code useRecords}) need no constructor of their own: Jackson
 * uses the canonical one, so it is enough to mark the required components. Records have no ancestors in
 * this library.
 * <p>
 * The parameters of a model are those of its parent, in the same order, followed by the ones the model
 * adds. A property is a parameter if it is read-only, or if it is required in a response:
 * <ul>
 * <li>{@code allOf} accumulates {@code required}, so a property stays required in all descendants, and a
 * descendant can make an inherited property required, with or without redeclaring it.</li>
 * <li>What a member of {@code oneOf} or {@code anyOf} requires is only required if that member matches, so
 * it is not enforced. {@link CodegenProperty#required} and {@link CodegenModel#allMandatory} include it,
 * which is why the requirements are read from the schema.</li>
 * <li>For a {@code writeOnly} property {@code required} only applies to requests.</li>
 * </ul>
 * What is enforced only affects the constructor. The declaration of a property is changed in one case only:
 * if an enforced property is declared as optional, it becomes required, so that field, accessors and
 * constructor agree. {@link CodegenProperty} instances are shared between models, so they are cloned before
 * being changed.
 */
class JavaJsonCreatorProcessor {
    private final Logger LOGGER = LoggerFactory.getLogger(JavaJsonCreatorProcessor.class);

    private static final String ENABLED = "x-java-json-creator";
    private static final String PARAMETERS = "x-java-json-creator-vars";
    private static final String FIELD_ASSIGNMENTS = "x-java-json-creator-assign-vars";
    private static final String SETTER_ASSIGNMENTS = "x-java-json-creator-setter-vars";
    private static final String SUPER_CALL = "x-java-json-creator-super-call";
    private static final String NULLABLE_GETTER_OVERRIDES = "x-java-json-creator-nullable-getter-vars";
    private static final String REQUIRED_COMPONENT = "x-java-json-creator-required";

    private final OpenAPI openAPI;
    private final boolean withXml;
    private final Map<CodegenModel, Creator> creators = new IdentityHashMap<>();

    JavaJsonCreatorProcessor(OpenAPI openAPI, boolean withXml) {
        this.openAPI = openAPI;
        this.withXml = withXml;
    }

    void process(Collection<CodegenModel> models) {
        for (CodegenModel model : models) {
            if (model.isEnum) {
                continue;
            }
            if (Boolean.TRUE.equals(model.vendorExtensions.get("x-is-record"))) {
                markRequiredComponents(model);
            } else {
                creatorOf(model);
            }
        }
    }

    private void markRequiredComponents(CodegenModel model) {
        Predicate<CodegenProperty> isRequiredHere = requirementsOf(model);
        for (CodegenProperty property : new ArrayList<>(model.vars)) {
            if (property.isWriteOnly || !isRequiredHere.test(property)) {
                continue;
            }
            CodegenProperty component;
            if (property.required) {
                component = property.clone();
                replace(model, property, component);
            } else {
                // like in a class: a component which must be present also has to be written if it is null
                component = makeRequired(model, property, null);
                if (isJsonNullable(property)) {
                    // the default of the JsonNullable does not fit the plain type, and an absent value is rejected
                    component.vendorExtensions.remove("x-record-initial-value");
                }
            }
            component.vendorExtensions.put(REQUIRED_COMPONENT, true);
        }
    }

    private static final class Creator {
        /**
         * A creator which passes nothing on to descendants.
         */
        private static final Creator NONE = new Creator(true, Collections.emptyMap(), Collections.emptySet(),
                Collections.emptyMap());

        /**
         * False if neither this model nor its descendants can have a creator.
         */
        private final boolean supported;
        /**
         * The declaration of all own and inherited properties, by name.
         */
        private final Map<String, CodegenProperty> properties;
        /**
         * The names of the properties which must not be missing.
         */
        private final Set<String> enforced;
        /**
         * The constructor parameters by name, in the order of the constructor signature.
         */
        private final Map<String, CodegenProperty> parameters;

        private Creator(boolean supported, Map<String, CodegenProperty> properties, Set<String> enforced,
                        Map<String, CodegenProperty> parameters) {
            this.supported = supported;
            this.properties = properties;
            this.enforced = enforced;
            this.parameters = parameters;
        }
    }

    private Creator creatorOf(CodegenModel model) {
        Creator creator = creators.get(model);
        if (creator == null) {
            // parents come first, because a model builds upon the parameters of its parent
            Creator parent = model.getParentModel() == null ? Creator.NONE : creatorOf(model.getParentModel());
            creator = createCreator(model, parent);
            creators.put(model, creator);
        }
        return creator;
    }

    private Creator createCreator(CodegenModel model, Creator parent) {
        if (!model.oneOf.isEmpty() || !model.anyOf.isEmpty()) {
            // model.mustache renders a wrapper class, which has neither the properties nor a creator
            return Creator.NONE;
        }
        Map<String, CodegenProperty> properties = new LinkedHashMap<>(parent.properties);
        if (!parent.supported || overridesWithDifferentType(model, parent)) {
            for (CodegenProperty property : model.vars) {
                properties.put(property.name, property);
            }
            return new Creator(false, properties, Collections.emptySet(), Collections.emptyMap());
        }

        Predicate<CodegenProperty> isRequiredHere = requirementsOf(model);
        Set<String> enforced = new HashSet<>(parent.enforced);

        Map<String, CodegenProperty> ownProperties = new LinkedHashMap<>();
        for (CodegenProperty property : new ArrayList<>(model.vars)) {
            CodegenProperty inherited = parent.properties.get(property.name);
            if (property.isWriteOnly || (inherited != null && inherited.isWriteOnly)) {
                enforced.remove(property.name);
            } else if (isRequiredHere.test(property)) {
                enforced.add(property.name);
            }
            ownProperties.put(property.name, enforced.contains(property.name) && !property.required
                    ? makeRequired(model, property, inherited)
                    : property);
        }
        properties.putAll(ownProperties);

        // inherited properties which this model makes required without redeclaring them
        Map<String, CodegenProperty> madeRequired = new LinkedHashMap<>();
        for (CodegenProperty inherited : parent.properties.values()) {
            if (!ownProperties.containsKey(inherited.name) && !parent.enforced.contains(inherited.name)
                    && !inherited.isWriteOnly && isRequiredHere.test(inherited)) {
                enforced.add(inherited.name);
                madeRequired.put(inherited.name, withRequired(inherited, true));
            }
        }
        properties.putAll(madeRequired);

        Map<String, CodegenProperty> parameters = new LinkedHashMap<>();
        for (String name : parent.parameters.keySet()) {
            parameters.put(name, withRequired(properties.get(name), enforced.contains(name)));
        }
        List<CodegenProperty> candidates = new ArrayList<>(ownProperties.values());
        candidates.addAll(madeRequired.values());
        for (CodegenProperty candidate : candidates) {
            boolean required = enforced.contains(candidate.name);
            // a read-only property can only get a value through the constructor
            if (parameters.containsKey(candidate.name) || !(required || candidate.isReadOnly)) {
                continue;
            }
            if (isUnbindableXmlList(candidate)) {
                if (required) {
                    LOGGER.warn("Property '{}' of model '{}' is required, but deserialization will not fail if it is missing: "
                            + "Jackson cannot bind a wrapped XML list through a @JsonCreator constructor if the name of its "
                            + "items differs from the name of the wrapper.", candidate.baseName, model.name);
                }
                continue;
            }
            parameters.put(candidate.name, withRequired(candidate, required));
        }

        // The inherited getter omits a null value, which the creator of this model would then reject. Fields in
        // JsonNullable need no override, because they tell null and absent apart.
        List<CodegenProperty> nullableGetterOverrides = madeRequired.values().stream()
                .filter(p -> p.isNullable && !parent.properties.get(p.name).required && !isJsonNullable(p))
                .collect(Collectors.toList());
        if (!nullableGetterOverrides.isEmpty()) {
            model.vendorExtensions.put(NULLABLE_GETTER_OVERRIDES, nullableGetterOverrides);
        }

        if (!parameters.isEmpty()) {
            addVendorExtensions(model, parent, ownProperties, madeRequired, parameters);
        }
        return new Creator(true, properties, enforced, parameters);
    }

    private void addVendorExtensions(CodegenModel model, Creator parent, Map<String, CodegenProperty> ownProperties,
                                     Map<String, CodegenProperty> madeRequired, Map<String, CodegenProperty> parameters) {
        List<CodegenProperty> fieldAssignments = new ArrayList<>();
        List<CodegenProperty> setterAssignments = new ArrayList<>();
        for (CodegenProperty parameter : parameters.values()) {
            if (ownProperties.containsKey(parameter.name)) {
                fieldAssignments.add(parameter);
            } else if (madeRequired.containsKey(parameter.name) && !parent.parameters.containsKey(parameter.name)) {
                // the field is private in an ancestor and its constructor does not take it
                setterAssignments.add(parameter);
            }
        }
        model.vendorExtensions.put(ENABLED, true);
        model.vendorExtensions.put(PARAMETERS, new ArrayList<>(parameters.values()));
        model.vendorExtensions.put(FIELD_ASSIGNMENTS, fieldAssignments);
        model.vendorExtensions.put(SETTER_ASSIGNMENTS, setterAssignments);
        model.vendorExtensions.put(SUPER_CALL, model.getParentModel() == null
                ? "this()"
                : "super(" + String.join(", ", parent.parameters.keySet()) + ")");
    }

    /**
     * A constructor cannot pass a parameter to the parent constructor if the model redeclares the
     * property with another type.
     */
    private boolean overridesWithDifferentType(CodegenModel model, Creator parent) {
        for (CodegenProperty property : model.vars) {
            CodegenProperty inherited = parent.properties.get(property.name);
            if (inherited != null && !Objects.equals(inherited.datatypeWithEnum, property.datatypeWithEnum)) {
                LOGGER.warn("Model '{}' redeclares the inherited property '{}' with another type. It gets no @JsonCreator "
                        + "constructor, and neither do its descendants, so missing required properties are accepted for them.",
                        model.name, property.baseName);
                return true;
            }
        }
        return false;
    }

    /**
     * Replaces an optional property of the model by a required copy.
     */
    private CodegenProperty makeRequired(CodegenModel model, CodegenProperty property, CodegenProperty inherited) {
        CodegenProperty copy = withRequired(property, true);
        // whether a field is wrapped in JsonNullable must match the ancestor which declares it, too
        copy.vendorExtensions.put(CodegenConstants.X_IS_JACKSON_OPTIONAL_NULLABLE,
                inherited != null && isJsonNullable(inherited));
        replace(model, property, copy);
        return copy;
    }

    private static void replace(CodegenModel model, CodegenProperty property, CodegenProperty copy) {
        for (List<CodegenProperty> list : Arrays.asList(model.vars, model.allVars, model.requiredVars, model.readOnlyVars)) {
            list.replaceAll(p -> p == property ? copy : p);
        }
    }

    private Predicate<CodegenProperty> requirementsOf(CodegenModel model) {
        Schema<?> schema = ModelUtils.getSchemas(openAPI).get(model.schemaName);
        if (schema == null) {
            return property -> property.required;
        }
        Set<String> names = new HashSet<>();
        collectRequired(schema, names, Collections.newSetFromMap(new IdentityHashMap<>()));
        return property -> names.contains(property.baseName);
    }

    /**
     * Collects the names which the schema requires unconditionally: its own and those of its {@code allOf}
     * members.
     */
    private void collectRequired(Schema<?> schema, Set<String> names, Set<Schema<?>> visited) {
        Schema<?> resolved = schema != null && schema.get$ref() != null
                ? ModelUtils.getReferencedSchema(openAPI, schema)
                : schema;
        if (resolved == null || !visited.add(resolved)) {
            return;
        }
        if (resolved.getRequired() != null) {
            names.addAll(resolved.getRequired());
        }
        // siblings of a $ref apply as well (OpenAPI 3.1)
        if (resolved != schema && schema.getRequired() != null) {
            names.addAll(schema.getRequired());
        }
        if (resolved.getAllOf() != null) {
            for (Object member : resolved.getAllOf()) {
                collectRequired((Schema<?>) member, names, visited);
            }
        }
    }

    private static boolean isJsonNullable(CodegenProperty property) {
        return Boolean.TRUE.equals(property.vendorExtensions.get(CodegenConstants.X_IS_JACKSON_OPTIONAL_NULLABLE));
    }

    private static CodegenProperty withRequired(CodegenProperty property, boolean required) {
        if (property.required == required) {
            return property;
        }
        CodegenProperty copy = property.clone();
        copy.required = required;
        return copy;
    }

    /**
     * Jackson's XML module renames a wrapped list property to the name of the wrapper element after the
     * constructor parameters have been collected. If the two names differ, deserialization fails with
     * "Could not find creator property". Without a constructor parameter the list is bound correctly.
     */
    private boolean isUnbindableXmlList(CodegenProperty property) {
        if (!withXml || !property.isContainer || !property.isXmlWrapped || property.items == null
                || StringUtils.isEmpty(property.items.xmlName)) {
            return false;
        }
        String wrapperName = StringUtils.isEmpty(property.xmlName) ? property.baseName : property.xmlName;
        return !property.items.xmlName.equals(wrapperName);
    }
}
