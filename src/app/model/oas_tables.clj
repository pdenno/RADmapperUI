(ns app.model.oas-tables
  "Base data for OAS Validation and Parsing")

;;; There are, I think 31 tables in the spec. Here are a few of them. 

(def OAS
  {:table-name :OAS
   :fields
   [{:field-name  :oas/openapi
     :typedef {:type :string :min 1 :max 1}
     :desc "REQUIRED. This string MUST be the semantic version number of the OpenAPI Specification version that the OpenAPI document uses. 
           The openapi field SHOULD be used by tooling specifications and clients to interpret the OpenAPI document. 
           This is not related to the API info.version string."}
    {:field-name :oas/info
     :typedef  {:type :InfoObject :min 1 :max 1}
     :desc "REQUIRED. Provides metadata about the API. The metadata MAY be used by tooling as required."}
    {:field-name :oas/servers
     :typedef {:type :vector :base-type :ServerObject}
     :desc "An array of Server Objects, which provide connectivity information to a target server. 
           If the servers property is not provided, or is an empty array, the default value would be a 
           Server Object with a url value of /."}
    {:field-name :oas/paths
     :typedef {:type :PathsObject :min 1 :max 1}
     :desc   "REQUIRED. The available paths and operations for the API."}
    {:field-name  :oas/components
     :typedef {:type :ComponentsObject}
     :desc  "An element to hold various schemas for the specification."}
    {:field-name :oas/security
     :typedef {:type :SecurityRequirementObject}
     :desc "A declaration of which security mechanisms can be used across the API. 
           The list of values includes alternative security requirement objects that can be used. 
           Only one of the security requirement objects need to be satisfied to authorize a request. 
           Individual operations can override this definition. 
           To make security optional, an empty security requirement ({}) can be included in the array."}
    {:field-name :oas/tags
     :typedef {:type :vector :base-type :TagObject}
     :desc "A list of tags used by the specification with additional metadata. 
            The order of the tags can be used to reflect on their order by the parsing tools. 
            Not all tags that are used by the Operation Object must be declared. 
            The tags that are not declared MAY be organized randomly or based on the tools' logic. 
            Each tag name in the list MUST be unique."}
     {:field-name :oas/externalDocs
      :typedef {:type :ExternalDocumentationObject}
      :desc "Additional external documentation."}]})

(def ComponentObject
  {:table-name :ComponentObject
   :fields
   [{:field-name :oas/schemas
     :typedef {:type :map :base-type #{:SchemaObject :ReferenceObject}}
     :desc "An object to hold reusable Schema Objects."}
    {:field-name :oas/responses
     :typedef {:type :map :base-type #{:ResponseObject :ReferenceObject}}
     :desc "An object to hold reusable Response Objects."}
    {:field-name :oas/parameters
     :typedef {:type :map :base-type #{:ParameterObject :ReferenceObject}}
     :desc "An object to hold reusable Parameter Objects."}
    {:field-name :oas/examples
     :typedef {:type :map :base-type #{:ExampleObject :ReferenceObject}}
     :desc "An object to hold reusable Example Objects."}
    {:field-name :oas/requestBodies
     :typedef {:type :map :base-type #{:RequestBodyObject :Reference Object}}
     :desc "An object to hold reusable Request Body Objects."}
    {:field-name :oas/headers
     :typedef {:type :map :base-type #{:HeaderObject :ReferenceObject}}
     :desc "An object to hold reusable Header Objects."}
    {:field-name  :oas/securitySchemes
     :typedef {:type :map :base-type #{:SecuritySchemeObject :ReferenceObject}}
     :desc "An object to hold reusable Security Scheme Objects."}
    {:field-name :oas/links
     :typedef {:type :map :base-type #{:LinkObject :ReferenceObject}}
     :desc "An object to hold reusable Link Objects."}
    {:field-name :oas/callbacks
     :typedef {:type :map :base-type #{:CallbackObject :ReferenceObject}}
     :desc "An object to hold reusable Callback Objects."}]})

;;; POD What does REQUIRED mean in this spec?
;;; Here I think it means that if type :$ref property appears, it must have a value.
;;; Above in OAS, I think it means that the property must appear in the object. 
(def ReferenceObject
  {:table-name :ReferenceObject
   :fields
   [{:field-name :js/$ref
     :typedef {:type :string}
     :desc "REQUIRED. The reference string."}]}) ; Don't take 'REQUIRED' here seriously.

(def SchemaObject
  {:table-name :SchemaObject
   :comment "SchemaObjects are, roughly speaking, JSON schema objects. 
             They are recursive on the property :js+/properties. 
             The differences are identified as follows:
             (1) The properties that are strictly JSON Schema properties are in the 'js' namespace.
             (2) Properties that re-interpret a JSON Schema concept are in the 'js+' namespace.
             (3) Properties define only in OAS are in the 'oas' namespace."
   :fields
   [{:field-name :js/title :ref :json-schema}
    {:field-name :js/multipleOf :ref :json-schema}
    {:field-name :js/maximum :ref :json-schema}
    {:field-name :js/exclusiveMaximum :ref :json-schema}
    {:field-name :js/minimum :ref :json-schema}
    {:field-name :js/exclusiveMinimum :ref :json-schema}
    {:field-name :js/maxLength :ref :json-schema}
    {:field-name :js/minLength :ref :json-schema}
    {:field-name :js/pattern :ref :json-schema
     :desc "This string SHOULD be a valid regular expression, according to 
            the Ecma-262 Edition 5.1 regular expression dialect"}
    {:field-name :js/maxItems :ref :json-schema}
    {:field-name :js/minItems :ref :json-schema}
    {:field-name :js/uniqueItems :ref :json-schema}
    {:field-name :js/maxProperties :ref :json-schema}
    {:field-name :js/minProperties :ref :json-schema}
    {:field-name :js/required :ref :json-schema}
    {:field-name :js/enum :ref :json-schema}

    ;; The JSON Schema extended ones. 
    {:field-name :js+/type
     :typedef {:type :string}
     :desc "Value MUST be a string. Multiple types via an array are not supported."}
    {:field-name :js+/allOf
     :typedef {:type :SchemaObject}
     :desc "Inline or referenced schema MUST be of a Schema Object and not a standard JSON Schema."}
    {:field-name :js+/oneOf
     :typedef {:type :SchemaObject}
     :desc "Inline or referenced schema MUST be of a Schema Object and not a standard JSON Schema."}
    {:field-name :js+/anyOf
     :typedef {:type :SchemaObject}
     :desc "Inline or referenced schema MUST be of a Schema Object and not a standard JSON Schema."}
    {:field-name :js+/not
     :typedef {:type :SchemaObject}
     :desc "Inline or referenced schema MUST be of a Schema Object and not a standard JSON Schema."}
    {:field-name :js+/items
     :typedef {:type :SchemaObject} ; The following description contradicts itself. 
     :desc "Value MUST be an object and not an array. 
            Inline or referenced schema MUST be of a Schema Object and not a standard JSON Schema. 
            items MUST be present if the type is array."}
    {:field-name :js+/properties
     :typedef {:type :SchemaObject}
     :desc "Property definitions MUST be a Schema Object and not a standard JSON Schema (inline or referenced)."}
    {:field-name :js+/additionalProperties
     :typedef {:type #{:boolean :object}} ; This is an outlier. Also, :desc is hard to understand. 
     :desc "Value can be boolean or object. Inline or referenced schema MUST be of a Schema Object 
            and not a standard JSON Schema. Consistent with JSON Schema, additionalProperties defaults to true."}
    {:field-name :js+/description
     :typedef {:type #{:string :rich-text}}
     :desc " CommonMark syntax MAY be used for rich text representation."}
    {:field-name :js+/format
     :typedef {:type :string} ; POD Needs investigation.
     :desc "See Data Type Formats for further details. 
            While relying on JSON Schema's defined formats, the OAS offers a few additional predefined formats."}
    {:field-name :js+/default
     :typedef {:type :comment/needs-investigation}
     :desc "The default value represents what would be assumed by the consumer of the input as the value 
            of the schema if one is not provided. 
            Unlike JSON Schema, the value MUST conform to the defined type for the Schema Object defined at the same level. 
            For example, if type is string, then default can be 'foo' but cannot be 1."}
    
    ;; The OAS-specific ones
    {:field-name :oas/nullable
     :typedef {:type :boolean}
     :desc "A true value adds 'null' to the allowed type specified by the type keyword, only if type is explicitly defined within the same Schema Object. 
            Other Schema Object constraints retain their defined behavior, and therefore may disallow the use of null as a value. 
            A false value leaves the specified or default type unmodified. The default value is false."}
    {:field-name :oas/discriminator
     :typedef {:type :DiscriminatorObject}
     :desc "Adds support for polymorphism. 
            The discriminator is an object name that is used to differentiate between other schemas which may satisfy the payload description. 
            See Composition and Inheritance for more details."}
    {:field-name :oas/readOnly
     :typedef {:type boolean}
     :scope :js+/properties
     :desc "Relevant only for Schema 'properties' definitions. 
            Declares the property as 'read only'. 
            This means that it MAY be sent as part of a response but SHOULD NOT be sent as part of the request. 
            If the property is marked as readOnly being true and is in the required list, the required will take effect on the response only. 
            A property MUST NOT be marked as both readOnly and writeOnly being true. Default value is false."}
    {:field-name :oas/writeOnly
     :typedef {:type :boolean}
     :scope :js+/properties
     :desc "Relevant only for Schema 'properties' definitions. 
            Declares the property as 'write only'. 
            Therefore, it MAY be sent as part of a request but SHOULD NOT be sent as part of the response. 
            If the property is marked as writeOnly being true and is in the required list, the required will take effect on the request only. 
             A property MUST NOT be marked as both readOnly and writeOnly being true. Default value is false."}
    {:field-name :oas/xml
     :typedef {:type :XMLObject}
     :scope :js+/properties
     :desc "This MAY be used only on properties schemas. 
            It has no effect on root schemas. 
            Adds additional metadata to describe the XML representation of this property."}
    {:field-name :oas/externalDocs
     :typedef {:type :ExternalDocumentationObject}
     :desc "Additional external documentation for this schema."}
    {:field-name :oas/example
     :typedef {:type :Any}
     :desc "A free-form property to include an example of an instance for this schema. 
            To represent examples that cannot be naturally represented in JSON or YAML, a string value can be 
            used to contain the example with escaping where necessary."}
    {:field-name :oas/deprecated
     :typedef {:type :boolean}
     :desc "Specifies that a schema is deprecated and SHOULD be transitioned out of usage. Default value is false."}]})

(def tables [OAS ComponentObject ReferenceObject SchemaObject])
(def schema-tables (zipmap (map :table-name tables) tables))

     
