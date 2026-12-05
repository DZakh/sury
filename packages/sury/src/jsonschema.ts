// Dialect types use the JSON Schema field names (`$ref`, `$schema`, `$defs`),
// not ReScript's `ref`/`schema`/`defs` aliases.

import {
  anyOfTag,
  arrayTag,
  baseSchema,
  booleanTag,
  copySchema,
  defsPath,
  getOrRethrow,
  inputExpression,
  type Internal,
  isLiteral,
  isOptional,
  jsonName,
  s as errorSymbol,
  neverTag,
  nullTag,
  numberTag,
  objectTag,
  openApi30,
  type Path,
  pathConcat,
  pathDynamic,
  pathEmpty,
  refTag,
  stringTag,
  SuryError,
  tagFlags,
  U,
  undefinedTag,
  unknown,
  unknownTag,
  reversedKey,
} from "./base";
import {
 json
} from "./advanced/json";
import {
 recursiveDecoder
} from "./advanced/recursive";
import {
 B_contentNode,
 B_isText,
 B_operationArg
} from "./builder";
import {
  array,
  arrayDecoder,
  dict,
  objectDecoder
} from "./composites";
import {
 schemaFactory
} from "./factory";
import {
  meta,
  Metadata_get,
  Metadata_Id_internal,
  Metadata_set,
  emptyOr,
  deepStrict,
  option,
  refineInput
} from "./modifiers";
import { viewSource } from "./factory";
import { unionCoveredReversed } from "./union";
import {
 assertResult
} from "./operations";
import {
 __setStandardJSONSchemaConverter
} from "./standard";
import {
 getOp,
 never_,
 parse,
 reverse
} from "./parse";
import {
 bool,
 float,
 integer,
 Literal_parse,
 string
} from "./primitives";
import {
  base64,
  base64url,
  duration,
  email,
  gt,
  gte,
  hostname,
  idnEmail,
  idnHostname,
  ipv4,
  ipv6,
  iri,
  iriReference,
  isoDate,
  isoDateTime,
  utcDateTime,
  isoTime,
  jsonPointer,
  lt,
  lte,
  maxLength,
  minLength,
  multipleOf,
  null_,
  pattern,
  relativeJsonPointer,
  union,
  uri,
  uriReference,
  uriTemplate,
  uuid
} from "./refinements";

/**
 * Primitive type
 * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01#section-6.1.1
 */
export type JSONSchemaTypeName =
  | "string"
  | "number"
  | "integer"
  | "boolean"
  | "object"
  | "array"
  | "null";

export type JSONSchemaArrayable<TItem> = TItem | TItem[];


export type JSONSchemaDefinition = JSONSchemaT | boolean;

/**
 * Every JSON Schema keyword the converters read or write, across all supported
 * dialects. The same set is spelled out in JSONSchema.res (the ReScript-facing
 * type) and in src/types/jsonschema.d.ts (the JS-facing `JSONSchema`, which also
 * splits per dialect for `inputJSONSchema`'s result). A keyword added to one
 * belongs in all three.
 *
 * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01
 */
export type JSONSchemaT = {
  $id?: string;
  $ref?: string;
  $schema?: string;
  /**
   * @see https://datatracker.ietf.org/doc/html/draft-bhutton-json-schema-00#section-8.2.4
   * @see https://datatracker.ietf.org/doc/html/draft-bhutton-json-schema-validation-00#appendix-A
   */
  $defs?: Record<string, JSONSchemaDefinition>;
  /**
   * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01#section-6.1
   */
  type?: JSONSchemaArrayable<JSONSchemaTypeName>;
  enum?: unknown[];
  const?: unknown;
  /**
   * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01#section-6.2
   */
  multipleOf?: number;
  maximum?: number;
  // draft-04/OpenAPI 3.0 spell exclusivity as a boolean modifier on
  // minimum/maximum; draft-06+ as an independent numeric bound.
  exclusiveMaximum?: number | boolean;
  minimum?: number;
  exclusiveMinimum?: number | boolean;
  /**
   * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01#section-6.3
   */
  maxLength?: number;
  minLength?: number;
  pattern?: string;
  /**
   * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01#section-6.4
   */
  items?: JSONSchemaArrayable<JSONSchemaDefinition>;
  prefixItems?: JSONSchemaDefinition[];
  additionalItems?: JSONSchemaDefinition;
  unevaluatedItems?: JSONSchemaDefinition;
  maxItems?: number;
  minItems?: number;
  uniqueItems?: boolean;
  contains?: JSONSchemaDefinition;
  minContains?: number;
  maxContains?: number;
  /**
   * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01#section-6.5
   */
  maxProperties?: number;
  minProperties?: number;
  required?: string[];
  properties?: Record<string, JSONSchemaDefinition>;
  patternProperties?: Record<string, JSONSchemaDefinition>;
  additionalProperties?: JSONSchemaDefinition;
  unevaluatedProperties?: JSONSchemaDefinition;
  dependencies?: Record<string, unknown>;
  dependentSchemas?: Record<string, JSONSchemaDefinition>;
  dependentRequired?: Record<string, string[]>;
  propertyNames?: JSONSchemaDefinition;
  /**
   * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01#section-6.6
   */
  if?: JSONSchemaDefinition;
  then?: JSONSchemaDefinition;
  else?: JSONSchemaDefinition;
  /**
   * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01#section-6.7
   */
  allOf?: JSONSchemaDefinition[];
  anyOf?: JSONSchemaDefinition[];
  oneOf?: JSONSchemaDefinition[];
  not?: JSONSchemaDefinition;
  /**
   * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01#section-7
   */
  format?: string;
  /**
   * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01#section-8
   */
  contentMediaType?: string;
  contentEncoding?: string;
  contentSchema?: JSONSchemaDefinition;
  /**
   * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01#section-9
   */
  definitions?: Record<string, JSONSchemaDefinition>;
  /**
   * @see https://tools.ietf.org/html/draft-handrews-json-schema-validation-01#section-10
   */
  title?: string;
  description?: string;
  deprecated?: boolean;
  nullable?: boolean;
  default?: unknown;
  readOnly?: boolean;
  writeOnly?: boolean;
  examples?: unknown[];
};


export type JsonSchemaTarget = "draft-07" | "draft-2020-12" | "openapi-3.0" | (string & {});

// Compared on every emit branch that differs by dialect; naming it once keeps
// the literal out of the bundle at each of those sites.
const draft202012 = "draft-2020-12";

export type StandardJsonSchemaOptions = {
  target: JsonSchemaTarget;
  libraryOptions?: Record<string, unknown>;
};

const jsonSchemaMetadataId: string = /* @__PURE__ */ Metadata_Id_internal("JSONSchema");

const jsonSchemaMerge = (a: JSONSchemaT, b: JSONSchemaT): JSONSchemaT =>
  Object.assign({}, a, b);

const isAnyJSONSchema = (definition: JSONSchemaDefinition | undefined): boolean =>
  definition === true || (!!definition && Object.keys(definition).length === 0);

// Everything the structural conversion didn't say, in precedence order: the
// user's own `S.extendJSONSchema` document lands last and so always wins.
const applyMetadataOverlay = (
  jsonSchema: JSONSchemaT,
  schema: Internal,
  path: Path,
  defs: Defs,
  target: JsonSchemaTarget
): void => {
  // Both read `.to` from the carrier, never from the target itself: the
  // encode-reverse only ever answers "a string", and the target's own input is
  // often not JSON at all - `S.blob` has no document, the string it encodes
  // into does.
  const to = schema.to;
  if (to !== U) {
    if (to.jsonSchema) {
      // Under what the structural emit already said, not over it: the carrier
      // describes what the string holds, and where the string's own format has
      // named what it IS - a JSON document carrying a base64 payload - that is
      // the more specific claim and the one a reader validates against.
      const carried = to.jsonSchema(to, target) as Record<string, unknown>;
      for (const key in carried) {
        if (!(key in jsonSchema)) {
          (jsonSchema as Record<string, unknown>)[key] = carried[key];
        }
      }
    }
    // `contentSchema` landed in draft 2019-09; draft-07 has no slot for it.
    if (schema.format === "json" && target === draft202012) {
      try {
        const contentSchema = internalToJSONSchema(to, path, defs, schema, target);
        // `{}` - what `S.json` converts to - says nothing the media type hasn't.
        if (Object.keys(contentSchema).length) {
          jsonSchema.contentSchema = contentSchema;
        }
      } catch (exn) {
        // A `.to` with no JSON Schema form (`S.bigint`, `S.uint8Array`) drops
        // the annotation rather than failing a conversion that has an answer.
        getOrRethrow(exn);
      }
    }
  }
  for (const k of ["description", "title", "deprecated"] as const) {
    if (schema[k] !== U) (jsonSchema as Record<string, unknown>)[k] = schema[k];
  }
  // Examples live on a schema in its input form, which is what this document
  // describes. A reversed copy carries none of its own (see `reverse`): the
  // original's are decoded through it to reach this side. Only a copy the
  // getter made has the cache as an own key, so this never forces a reverse -
  // the `.to` path above renders a val's schema, whose members the builder
  // makes without the prototype a reverse needs. A never or async decode
  // drops them: metadata is not a value operation.
  const examples = schema.examples;
  if (examples !== U) {
    jsonSchema.examples = examples;
  } else if (Object.hasOwn(schema, reversedKey)) {
    const original = schema.r!;
    if (original.examples !== U) {
      try {
        jsonSchema.examples = original.examples.map(
          getOp(0, 1, original) as (v: unknown) => unknown,
        );
      } catch (_exn) {}
    }
  }
  const metadataRawSchema = Metadata_get(schema, jsonSchemaMetadataId) as
    | JSONSchemaT
    | undefined;
  if (metadataRawSchema !== U) Object.assign(jsonSchema, positionalFor(metadataRawSchema, target));
}

// Positional items are spelled per dialect: `prefixItems` + `items` from draft
// 2020-12, an `items` array + `additionalItems` before it, and OpenAPI 3.0,
// which has neither, the `anyOf` of them S.tuple writes. An overlay written in
// one is re-spelled for the target, or the document means something else.
const positionalFor = (raw: JSONSchemaT, target: JsonSchemaTarget): JSONSchemaT => {
  const prefix = raw.prefixItems ?? (Array.isArray(raw.items) ? raw.items : U);
  if (prefix === U) return raw;
  const rest = raw.prefixItems !== U ? (raw.items as JSONSchemaDefinition | undefined) : raw.additionalItems;
  const out: JSONSchemaT = { ...raw };
  delete out.prefixItems;
  delete out.items;
  delete out.additionalItems;
  if (target === draft202012) {
    out.prefixItems = prefix;
    if (rest !== U) out.items = rest;
  } else if (target === openApi30) {
    out.items = { anyOf: prefix };
  } else {
    out.items = prefix;
    if (rest !== U) out.additionalItems = rest;
  }
  return out;
};

// A ref is published by the definition it carries, a view counted as its
// source (`viewSource`), under its name unless
// another definition already took that key (specs/recursive-same-name.yaml).
type Defs = [string, Internal][];

const refKey = (defs: Defs, ref: Internal, path: Path): string => {
  const found = ref.definition!();
  if (found === U)
    throw new SuryError({
      code: "invalid_operation",
      path,
      reason: `${ref.name} is used before S.recursive returns its definition`,
    });
  const def = viewSource(found);
  let entry = defs.find((e) => e[1] === def);
  if (entry === U) {
    const name = ref["$ref"]!.slice(8);
    let key = name;
    for (let i = 2; defs.some((e) => e[0] === key); i++) key = name + i;
    defs.push((entry = [key, def]));
  }
  return entry[0];
};

const internalToJSONSchema = (
  schema: Internal,
  path: Path,
  defs: Defs,
  parent: Internal,
  target: JsonSchemaTarget
): JSONSchemaT => {
  // When a schema has `.to`, we can try to encode-reverse it to get a more
  // precise JSON schema (e.g. `format: "date-time"` for `S.string->S.to(S.date)`).
  // For a user-applied `.to` on a union (no `parser`) the encode-reverse output
  // is the schema produced by the union decoder, already shrunk to the
  // surviving variants - exactly what a downstream JSON Schema should describe.
  // Unions with a `parser` come from the option machinery (S.option,
  // Option.getOrWith, ...) where the union's anyOf is the input format we want
  // to keep describing. Object/array still need their nested item metadata, so
  // they keep using the base path.
  const tagFlag = tagFlags[schema.type]!;
  const to = schema.to;
  // A string converted to a string carrying the same content (`S.email` to
  // `S.string`, or back) is the same text checked both ways, so it is the two
  // nodes' own descriptions overlaid. The encode-reverse below can't tell:
  // the identity conversion leaves the reversed node, `.to` and all, as the
  // parse output, and reversing that hands back the one being reversed. A
  // content boundary (`S.base64` to `S.jsonString`) is a repacking, not the
  // same text, and keeps the reverse. A plain string read as a format's text
  // (`"unpack"`, or a payload it declared) is that same text too, and the
  // format's own description, payload included, is the input's - behind a
  // nullish arm as well, since a string never produces one, but not beside a
  // second text arm, which would accept what the annotation rejects.
  const read =
    to !== U && (tagFlag & 2) && to.anyOf?.every((arm) => arm.flags & 3 || tagFlags[arm.type]! & (16 | 32))
      ? B_contentNode(to)
      : to;
  if (
    read !== U &&
    (tagFlag & 2) &&
    (tagFlags[read.type]! & 2) &&
    ((read.to === U && !((read.flags ^ schema.flags) & 3)) || (read.flags & 4 && B_isText(schema)))
  ) {
    return jsonSchemaMerge(
      internalToJSONSchemaBase(read, path, defs, parent, target),
      internalToJSONSchemaBase(schema, path, defs, parent, target)
    );
  }
  const hasUserTo =
    !!schema.to &&
    !(tagFlag & (64 | 128)) &&
    // A ref stands for its definition, an object or array or union the same
    // way. A codec's decode lands on a ref of its own compiling, whose
    // definition is the codec's working copy and not the one the author wrote.
    // `S.json` is the document itself, not a definition, and keeps the path.
    !(tagFlag & 512 && !(schema.flags & 16)) &&
    !((tagFlag & 256) && !!schema.parser);
  if (hasUserTo) {
    let encoded: JSONSchemaT | undefined;
    try {
      const parsed = parse(B_operationArg(unknown, reverse(schema), 0)).s;
      // A literal whose reverse parses back to a chain from that literal
      // (`"a"` into `"a"`, or into `S.string` narrowed back to `"a"`) would
      // come back here forever: it is the literal's own schema.
      if (!(isLiteral(parsed) && parsed.to !== U && (parsed.const === parsed.to.const || (isLiteral(schema) && parsed.const === schema.const)))) {
        encoded = internalToJSONSchema(parsed, path, defs, parent, target);
      }
    } catch (exn) {
      getOrRethrow(exn);
    }
    if (encoded !== U) {
      applyMetadataOverlay(encoded, schema, path, defs, target);
      return encoded;
    }
  }
  return internalToJSONSchemaBase(schema, path, defs, parent, target);
}

// String formats with no JSON Schema keyword of their own name, mapped to what
// is emitted in its place. `uuidv*` and `http-url` narrow a format that does
// exist, so they keep it and let their `pattern` carry the rest; the others
// have no keyword at all and travel as `pattern` alone. Either way the
// constraint round-trips as behavior rather than as a name, which is why none
// of them needs an entry in `stringFormatSchemas` below.
//
// `cidrv6` is the one member with no `pattern` to fall back on (see
// refinements.ts), so it emits a bare string and round-trips widened.
//
// Null-prototype for the reason `stringFormatSchemas` is: the lookup key is a
// format name, and `"constructor"` against a plain literal resolves up the
// chain to a function, which `if (name)` would then emit as a format.
const jsonSchemaFormat = {
  __proto__: null,
  cuid: "",
  cuid2: "",
  ulid: "",
  ksuid: "",
  xid: "",
  nanoid: "",
  e164: "",
  mac: "",
  hex: "",
  cidrv4: "",
  cidrv6: "",
  uuidv4: "uuid",
  uuidv6: "uuid",
  uuidv7: "uuid",
  "http-url": "uri",
  env: "",
  queryString: "",
} as unknown as Record<string, string | undefined>;

const internalToJSONSchemaBase = (
  schema: Internal,
  path: Path,
  defs: Defs,
  parent: Internal,
  target: JsonSchemaTarget
): JSONSchemaT => {
  const jsonSchema: JSONSchemaT = {};
  const js = (s: Internal, p: Path) => internalToJSONSchema(s, p, defs, schema, target);
  const dyn = pathConcat(path, pathDynamic);
  // OpenAPI 3.0 has no `const`; describe a single allowed value with `enum`.
  const setConstOrEnum = (value: unknown) => {
    target === openApi30 ? (jsonSchema.enum = [value]) : (jsonSchema.const = value);
  };
  const tag = schema.type;
  if (tag === stringTag) {
    const const_ = schema.const as string | undefined;
    const format = schema.format;
    jsonSchema.type = "string";
    // String formats store the JSON Schema name verbatim, so they pass
    // through. The content formats and the `jsonSchemaFormat` family are the
    // exceptions - a denylist costs less than an allowlist of the rest, and
    // stays flat as formats are added.
    if (format === "base64" || format === "base64url") {
      target === openApi30
        ? (jsonSchema.format = format === "base64" ? "byte" : format)
        : (jsonSchema.contentEncoding = format);
    } else if (format === "json") {
      // OpenAPI 3.0 has no `contentMediaType` and no `json` format. Drafts
      // spell the document as media type, never as `format: "json"`.
      if (target !== openApi30) jsonSchema.contentMediaType = "application/json";
    } else if (format !== U) {
      const alias = jsonSchemaFormat[format];
      const name = alias === U ? format : alias;
      if (name) jsonSchema.format = name;
    }
    if (schema.minLength !== U) jsonSchema.minLength = schema.minLength;
    if (schema.maxLength !== U) jsonSchema.maxLength = schema.maxLength;
    if (schema.pattern !== U) jsonSchema.pattern = schema.pattern.source;
    if (const_ !== U) setConstOrEnum(const_);
  } else if (tag === numberTag) {
    const const_ = schema.const as number | undefined;
    // A bigint schema never reaches here (it fails as non-JSON first), so the
    // `number | bigint` bound fields are always numbers by this point. The
    // refinements keep at most one per side, so these are mutually exclusive.
    const minimum = schema.minimum as number | undefined;
    const maximum = schema.maximum as number | undefined;
    const exclusiveMinimum = schema.exclusiveMinimum as number | undefined;
    const exclusiveMaximum = schema.exclusiveMaximum as number | undefined;
    // int32 and port carry their range as bound fields, so nothing
    // format-specific is left to emit here - and a user bound that superseded
    // one of them has already cleared it.
    jsonSchema.type = schema.format !== U ? "integer" : "number";
    if (schema.multipleOf !== U) jsonSchema.multipleOf = schema.multipleOf as number;
    if (minimum !== U) jsonSchema.minimum = minimum;
    if (maximum !== U) jsonSchema.maximum = maximum;
    // draft-06 made exclusive bounds independent numeric keywords; draft-04 -
    // which OpenAPI 3.0 follows - spells them as booleans modifying
    // minimum/maximum.
    if (exclusiveMinimum !== U) {
      if (target === openApi30) {
        jsonSchema.minimum = exclusiveMinimum;
        jsonSchema.exclusiveMinimum = true;
      } else jsonSchema.exclusiveMinimum = exclusiveMinimum;
    }
    if (exclusiveMaximum !== U) {
      if (target === openApi30) {
        jsonSchema.maximum = exclusiveMaximum;
        jsonSchema.exclusiveMaximum = true;
      } else jsonSchema.exclusiveMaximum = exclusiveMaximum;
    }
    if (const_ !== U) setConstOrEnum(const_);
  } else if (tag === booleanTag) {
    jsonSchema.type = "boolean";
    if (schema.const !== U) setConstOrEnum(schema.const);
  } else if (tag === arrayTag) {
    const additionalItems = schema.additionalItems!;
    const items = schema.items!;
    if (items.length === 0 && typeof additionalItems === "object") {
      jsonSchema.items = js(additionalItems, dyn);
      jsonSchema.type = "array";
      if (schema.minItems !== U) jsonSchema.minItems = schema.minItems;
      if (schema.maxItems !== U) jsonSchema.maxItems = schema.maxItems;
    } else {
      const itemDefinitions = items.map((item, i) => js(item, pathConcat(path, [i])));
      const itemsNumber = itemDefinitions.length;
      let minItems = itemsNumber;
      if (typeof additionalItems === "object") {
        while (minItems > 0 && isOptional(items[minItems - 1]!)) minItems--;
      }

      jsonSchema.type = "array";
      if (schema.minItems !== U || minItems !== 0) {
        jsonSchema.minItems = schema.minItems ?? minItems;
      }
      if (schema.maxItems !== U || typeof additionalItems !== "object") {
        jsonSchema.maxItems = schema.maxItems ?? itemsNumber;
      }
      // An empty `items` array, or `anyOf`, is no valid schema in any dialect:
      // `maxItems` already says there are none. OpenAPI 3.0 requires `items`
      // on an array, which any schema satisfies.
      if (!itemsNumber) {
        if (target === openApi30) jsonSchema.items = {};
      } else if (target === draft202012) jsonSchema.prefixItems = itemDefinitions;
      else jsonSchema.items = target === openApi30 ? { anyOf: itemDefinitions } : itemDefinitions;
      if (typeof additionalItems === "object") {
        const rest: JSONSchemaDefinition =
          additionalItems.type === neverTag ? false : js(additionalItems, dyn);
        if (rest === false || Object.keys(rest).length) {
          if (target === draft202012) jsonSchema.items = rest;
          else if (target !== openApi30) jsonSchema.additionalItems = rest;
        }
      }
    }
  } else if (tag === anyOfTag) {
    const literals: unknown[] = [];
    const items: JSONSchemaT[] = [];
    const seen: Record<string, boolean> = {};

    const anyOf = schema.anyOf!;
    const optionalSlot =
      parent.type === objectTag ||
      (parent.type === arrayTag &&
        typeof parent.additionalItems === "object" &&
        parent.items!.includes(schema));
    // A missing value reads through the first arm that takes it, so only that
    // arm's default is advertised: the union's own when that arm is its
    // `undefined`, otherwise the taking member's, which renders it itself.
    // `s.fieldOr`'s own parser reads it ahead of every arm.
    const taker = optionalSlot && schema.parser === U && anyOf.find(isOptional);
    const ownsEmpty = taker ? taker.type === undefinedTag : schema.default !== U;
    if (schema.default !== U && (!taker || (ownsEmpty && taker.to !== U))) {
      jsonSchema.default = schema.default;
    }
    const ordered = anyOf.filter((child) => child.type !== nullTag && !unionCoveredReversed(child, anyOf));
    ordered.concat(anyOf.filter((child) => child.type === nullTag)).forEach((childSchema) => {
      if (childSchema.type === undefinedTag && optionalSlot) return;
      // A union nested in an optional slot's union answers to the same slot, so
      // its own `undefined` is the slot being absent too.
      const childJsonSchema = internalToJSONSchema(
        childSchema,
        path,
        defs,
        childSchema.type === anyOfTag && optionalSlot ? parent : schema,
        target
      );
      if (childSchema.type === anyOfTag && (ownsEmpty || (taker && childSchema !== taker))) {
        delete childJsonSchema.default;
      }
      // Collapse structurally-identical members (e.g. variants coercing to
      // the same `.to` target) so the union renders as `T`, not `anyOf:[T,T]`.
      const key = JSON.stringify(childJsonSchema);
      if (!(key in seen)) {
        seen[key] = true;
        items.push(childJsonSchema);
        if (isLiteral(childSchema)) literals.push(childSchema.const);
      }
    });

    const itemsNumber = items.length;

    // Detect whether a definition is the "null" representation for the
    // current target. Sury models nullable as a union `[X, null]`; for
    // openapi-3.0 the null variant is `{enum:[null]}` (see the Null case),
    // for other targets it is `{type:"null"}`.
    const isNullDefinition = (d: JSONSchemaDefinition): boolean =>
      typeof d !== "boolean" &&
      (d.type === "null" || (d.enum !== U && d.enum.length === 1 && d.enum[0] === null));

    if (itemsNumber === 1) {
      Object.assign(jsonSchema, items[0]);
    } else if (literals.length === itemsNumber) {
      jsonSchema.enum = literals;
    } else if (
      // OpenAPI 3.0 collapse of `X | null` into `{...X, nullable: true}`.
      target === openApi30 &&
      itemsNumber === 2 &&
      (isNullDefinition(items[0]!) || isNullDefinition(items[1]!))
    ) {
      const nullIsFirst = isNullDefinition(items[0]!);
      const nonNull = items[nullIsFirst ? 1 : 0]!;
      if (typeof nonNull !== "boolean") {
        Object.assign(jsonSchema, nonNull);
        jsonSchema.nullable = true;
      } else {
        // `Any`/`Never` non-null variants can't be merged into a single
        // nullable schema; fall back to anyOf.
        jsonSchema.anyOf = items;
      }
    } else {
      jsonSchema.anyOf = items;
    }
  } else if (tag === objectTag) {
    const properties = schema.properties!;
    const additionalItems = schema.additionalItems!;
    const required: string[] = [];
    const jsonProperties: Record<string, JSONSchemaDefinition> = Object.create(null);
    for (const key of Object.keys(properties)) {
      const itemSchema = properties[key]!;
      if (!isOptional(itemSchema)) required.push(key);
      jsonProperties[key] = js(itemSchema, pathConcat(path, [key]));
    }

    jsonSchema.type = "object";
    if (Object.keys(jsonProperties).length !== 0 || typeof additionalItems !== "object") {
      jsonSchema.properties = jsonProperties;
    }
    if (typeof additionalItems === "object") {
      const rest = js(additionalItems, dyn);
      if (Object.keys(rest).length !== 0) jsonSchema.additionalProperties = rest;
    } else if (additionalItems === "strict") {
      jsonSchema.additionalProperties = false;
    }
    if (required.length !== 0) jsonSchema.required = required;
  } else if (tag === refTag && schema["$ref"] === `${defsPath}${jsonName}`) {
    // S.json → empty {}
  } else if (tag === unknownTag) {
    // `{}` accepts any instance, which is exactly what unknown and any admit.
  } else if (tag === refTag) {
    jsonSchema.$ref = defsPath + refKey(defs, schema, path);
  } else if (tag === nullTag) {
    // OpenAPI 3.0 has no `null` type. Use an enum as a workaround.
    target === openApi30 ? (jsonSchema.enum = [null]) : (jsonSchema.type = "null");
  } else if (tag === neverTag) {
    jsonSchema.not = {};
  } else {
    // Not `invalid_input`: nothing was parsed, so there is no input to report
    // and no schema a value failed against. What failed is the conversion
    // itself, on a schema that has no JSON Schema equivalent - which is what
    // `invalid_operation` describes. The offending schema is named in the
    // reason and located by `path`.
    const offender = (tagFlags[parent.type]! & 256) ? parent : schema;
    throw new SuryError({
      code: "invalid_operation",
      path,
      reason: `Expected ${jsonName}, received ${inputExpression(offender)}`,
    });
  }

  applyMetadataOverlay(jsonSchema, schema, path, defs, target);
  return jsonSchema;
}

export type JSONSchemaOptions = { target?: JsonSchemaTarget };

// @__NO_SIDE_EFFECTS__
export const inputJSONSchema = (schema: Internal, options?: JSONSchemaOptions): JSONSchemaT => {
  // When no options object is provided we keep the historical behavior: default
  // to "draft-07" and do NOT stamp `$schema`. With options, an unsupported
  // target throws up front (even for openapi-3.0, which stamps no `$schema`).
  const target: JsonSchemaTarget =
    options !== U && options.target !== U ? options.target : "draft-07";
  let schemaUri: string | undefined;
  if (options !== U) {
    if (target === "draft-07") schemaUri = "http://json-schema.org/draft-07/schema#";
    else if (target === draft202012) schemaUri = "https://json-schema.org/draft/2020-12/schema";
    else if (target !== openApi30) refError(`Unsupported JSON Schema target: ${target}`);
  }
  const defs: Defs = [];
  const jsonSchema = internalToJSONSchema(schema, pathEmpty, defs, schema, target);
  if (options !== U) delete jsonSchema.$schema;
  // Null prototype: a key is a name the author chose, and `__proto__` would
  // set a prototype instead of taking one.
  const jsonSchemDefs: Record<string, JSONSchemaDefinition> = Object.create(null);
  // Converting a def body can reach defs of its own, so the list grows while it
  // is walked. `S.json` never lands in it: its `$ref` converts to `{}`.
  for (let i = 0; i < defs.length; i++) {
    const [key, def] = defs[i]!;
    jsonSchemDefs[key] = internalToJSONSchema(def, pathEmpty, defs, def, target);
  }
  if (Object.keys(jsonSchemDefs).length) jsonSchema.$defs = jsonSchemDefs;
  if (schemaUri !== U) jsonSchema.$schema = schemaUri;
  return jsonSchema;
};

// `S.reverse` swaps Input <-> Output, and the conversion always describes the
// input type of what it receives.
// @__NO_SIDE_EFFECTS__
export const outputJSONSchema = (schema: Internal, options?: JSONSchemaOptions): JSONSchemaT =>
  inputJSONSchema(reverse(schema), options);

// Wiring this inside a function (vs top level) is what makes the converter and
// `reverse` tree-shakeable.
//
// Mirrors @valibot/to-json-schema's `toStandardJsonSchema`: the `target` option
// selects the JSON Schema dialect (and the stamped `$schema` URI), and an
// unsupported target throws.
export const enableStandardJSONSchema = (): void => {
  __setStandardJSONSchemaConverter((schema, options, isOutput) =>
    // Passing an options object (vs none) is what makes the conversion stamp
    // `$schema`, which the Standard JSON Schema spec requires.
    (isOutput ? outputJSONSchema : inputJSONSchema)(schema, { target: options.target })
  );
};

// @__NO_SIDE_EFFECTS__
export const extendJSONSchema = (schema: Internal, jsonSchema: JSONSchemaT): Internal => {
  const existing = Metadata_get(schema, jsonSchemaMetadataId) as JSONSchemaT | undefined;
  return Metadata_set(
    schema,
    jsonSchemaMetadataId,
    existing !== U ? jsonSchemaMerge(existing, jsonSchema) : jsonSchema
  );
};


// `const`/`enum` values. An object or array goes through schemaFactory (what
// `S.literal` is) so it becomes a structural schema whose fields are literals,
// matching the document's meaning - a deep comparison. Literal_parse would
// make it an instance literal compared by reference, which rejects every value
// but the one the document object itself was built from.
const primitiveToSchema = (primitive: unknown): Internal =>
  primitive !== null && typeof primitive === "object"
    ? // deepStrict because `const` is equality, not a shape: an object with an
      // extra property is a different value, where a plain object schema would
      // ignore the extra and accept it. Cloned first: schemaFactory converts
      // its definition in place, and this one belongs to the caller's
      // document (which is JSON, so the round-trip is lossless).
      deepStrict(schemaFactory(JSON.parse(JSON.stringify(primitive))))
    : Literal_parse(primitive);

// The inverse of the format pass-through in inputJSONSchema. Every format name
// Sury can emit has to round-trip back to the schema that emitted it, so a
// format added on one side without the other is a reversibility bug - with the
// `jsonSchemaFormat` family the one exception, since what it emits is the
// pattern beside the name (or instead of it) and that reads back on its own. A
// record rather than a branch chain: reaching fromJSONSchema at all means
// wanting the whole vocabulary, so there is nothing here for a bundler to drop
// anyway.
//
// Null-prototype because the key is attacker-controlled: `format: "constructor"`
// against a plain literal resolves up the chain to a truthy function, which then
// flows on as if it were a schema instead of falling back to `string`.
const stringFormatSchemas = {
  __proto__: null,
  "date-time": isoDateTime,
  date: isoDate,
  time: isoTime,
  duration: duration,
  email: email,
  "idn-email": idnEmail,
  hostname: hostname,
  "idn-hostname": idnHostname,
  ipv4: ipv4,
  ipv6: ipv6,
  uri: uri,
  "uri-reference": uriReference,
  "uri-template": uriTemplate,
  iri: iri,
  "iri-reference": iriReference,
  uuid: uuid,
  "json-pointer": jsonPointer,
  "relative-json-pointer": relativeJsonPointer,
  // OpenAPI 3.0's spelling of a base64 payload; every other dialect spells it
  // `contentEncoding`, which the string branch reads separately.
  byte: base64,
  base64url: base64url,
} as unknown as Record<string, Internal | undefined>;

const contentEncodingSchemas = {
  __proto__: null,
  base64: base64,
  base64url: base64url,
} as unknown as Record<string, Internal | undefined>;

// draft-04 (and OpenAPI 3.0) make `exclusiveMinimum` a boolean that flips the
// meaning of `minimum`; draft-06+ make it an independent numeric bound. `true`
// therefore consumes `minimum` rather than adding a second bound, and the two
// spellings never both apply.
const exclusiveBound = (inc?: number, exc?: number | boolean): number | undefined =>
  exc === true ? inc : typeof exc === "number" ? exc : U;
const inclusiveBound = (inc?: number, exc?: number | boolean): number | undefined =>
  exc === true ? U : inc;

// The integer and number branches read the same four keywords the same way,
// so they share one pass rather than each spelling it out.
const withNumericBounds = (schema: Internal, jsonSchema: JSONSchemaT): Internal => {
  const min = inclusiveBound(jsonSchema.minimum, jsonSchema.exclusiveMinimum);
  const exMin = exclusiveBound(jsonSchema.minimum, jsonSchema.exclusiveMinimum);
  const max = inclusiveBound(jsonSchema.maximum, jsonSchema.exclusiveMaximum);
  const exMax = exclusiveBound(jsonSchema.maximum, jsonSchema.exclusiveMaximum);
  for (const [v, fn] of [[min, gte], [exMin, gt], [max, lte], [exMax, lt]] as const) {
    if (v !== U) schema = applyBound(schema, fn, v);
  }
  // `multipleOf: 1` on an integer schema restates what the format already
  // checks - storing it would emit a keyword the author's document may not
  // have had (the int-schema branches synthesize integer from other spellings).
  if (jsonSchema.multipleOf !== U && !(schema.format !== U && jsonSchema.multipleOf === 1)) {
    schema = applyBound(schema, multipleOf, jsonSchema.multipleOf);
  }
  return schema;
};

const toIntSchema = (jsonSchema: JSONSchemaT): Internal => withNumericBounds(integer, jsonSchema);

// Assertion keywords Sury doesn't model. Silently ignoring one widens the
// schema - the validator then accepts data the author wrote the keyword to
// reject - so creation fails instead. Annotations (`title`, `default`,
// `$comment`, …) are ignored on purpose and stay out of this list.
const unsupportedKeywords = [
  "$dynamicRef",
  "$recursiveRef",
  "unevaluatedProperties",
  "unevaluatedItems",
];

// Which JSON type each assertion keyword constrains. A keyword says nothing
// about an instance of any other type - `{minLength: 3}` accepts `42` - so a
// schema without `type` has to apply each group only to its own type.
const keywordTypes: [JSONSchemaTypeName, string[]][] = [
  ["string", ["pattern", "minLength", "maxLength"]],
  ["number", ["minimum", "maximum", "exclusiveMinimum", "exclusiveMaximum", "multipleOf"]],
  ["object", ["properties", "required", "additionalProperties"]],
  ["array", ["items", "prefixItems", "minItems", "maxItems"]],
];

// The keywords that layer on top of a base type rather than describing one.
// Pinning a type - for a `type` array member, or for an untyped document's
// per-type pass - has to drop them, or every member re-applies the whole
// document.
const layeredKeywords = [
  "nullable",
  "enum",
  "const",
  "allOf",
  "anyOf",
  "oneOf",
  "not",
  "if",
  "then",
  "else",
  "default",
  "title",
  "description",
  "deprecated",
  "examples",
];

// `required` names keys the shape around it can't make mandatory - a `dict`,
// or an object whose `additionalProperties` schema keeps it one.
const withRequired = (schema: Internal, required: string[]): Internal =>
  refineInput(
    schema,
    (data: unknown) => required.every((key) => (data as Record<string, unknown>)[key] !== U && Object.hasOwn(data as object, key)),
    "Should contain every required property."
  );

// A schema that can't compile passes nothing, rather than failing the whole
// conversion.
// JSON has no `undefined`: an object key holding it, as an absent optional
// field reads, is one the instance doesn't have.
const withoutUndefined = (data: unknown): unknown => {
  if (data === null || typeof data !== "object" || Array.isArray(data)) return data;
  for (const key in data) {
    if ((data as Record<string, unknown>)[key] === U) {
      const copy: Record<string, unknown> = {};
      for (const k in data) if ((data as Record<string, unknown>)[k] !== U) copy[k] = (data as Record<string, unknown>)[k];
      return copy;
    }
  }
  return data;
};

const passesSchema = (data: unknown, schema: Internal): boolean => {
  try {
    return (getOp(4096 | 1024, 2, unknown, schema, assertResult) as (input: unknown) => boolean)(withoutUndefined(data));
  } catch {
    return false;
  }
};

const isJsonObject = (data: unknown): data is Record<string, unknown> =>
  typeof data === "object" && data !== null && !Array.isArray(data);

const jsonEqual = (a: unknown, b: unknown): boolean => {
  if (a === b) return true;
  if (a === null || b === null || typeof a !== "object" || typeof b !== "object") {
    return false;
  }
  if (Array.isArray(a)) {
    if (!Array.isArray(b) || a.length !== b.length) return false;
    for (let i = 0; i < a.length; i++) {
      if (!jsonEqual(a[i], b[i])) return false;
    }
    return true;
  }
  if (Array.isArray(b)) return false;
  const left = a as Record<string, unknown>;
  const right = b as Record<string, unknown>;
  const keys = Object.keys(left);
  if (keys.length !== Object.keys(right).length) return false;
  for (let i = 0; i < keys.length; i++) {
    const key = keys[i]!;
    if (!Object.hasOwn(right, key) || !jsonEqual(left[key], right[key])) return false;
  }
  return true;
};

const jsonItemsUnique = (items: unknown[]): boolean => {
  const end = items.length;
  for (let i = 0; i < end; i++) {
    for (let j = i + 1; j < end; j++) {
      if (jsonEqual(items[i], items[j])) return false;
    }
  }
  return true;
};

const B_invalidLengthRange = (
  minimum = 0,
  maximum = minimum
): boolean =>
  !Number.isSafeInteger(minimum) ||
  minimum < 0 ||
  !Number.isSafeInteger(maximum) ||
  maximum < minimum;

// `default` is an annotation, not an assertion: a document may carry one its own
// property schema rejects (`{type: "integer", default: ""}` is everywhere in
// hand-written OpenAPI) and it still has to load. `emptyOr` panics on that,
// because writing one by hand *is* a caller bug - so an unusable default falls
// back to a plain optional that keeps the annotation for the round-trip. Same
// shape as `applyBound`: a SuryError still escapes.
const withDefault = (property: Internal, defaultValue: unknown): Internal => {
  const optional = option(property);
  try {
    return emptyOr(optional, defaultValue);
  } catch (exn) {
    if (exn && (exn as { s?: symbol }).s === errorSymbol) throw exn;
    return extendJSONSchema(optional, { default: defaultValue });
  }
};

// The keywords that read the same instance as the base shape, in the order
// fromJSONSchema applies them. Each can pass on an object and fail on it once
// the keys its `properties` don't declare are stripped, so a base they sit
// beside keeps those keys instead. `maxProperties` and `propertyNames` only
// get easier to pass with fewer keys and stay out.
const readsWholeInstance = [
  "allOf",
  "anyOf",
  "oneOf",
  "not",
  "if",
  "minProperties",
  "dependentRequired",
  "dependentSchemas",
  "dependencies",
];

// The keys those keywords read beyond the base's own: listed, so the base
// declares them as JSON and keeps its own fields' defaults, paths and checks,
// or `true` where they can't be listed (a count, a pattern, a ref).
type Kept = string[] | true | undefined;

const keptJoin = (a: Kept, b: Kept): Kept =>
  a === true || b === true ? true : a === U ? b : b === U ? a : a.concat(b);

const keysRead = (definition: JSONSchemaDefinition | undefined): Kept => {
  if (definition === U || typeof definition === "boolean") return U;
  if (definition["$ref"] !== U || definition.patternProperties !== U) return true;
  let kept: Kept = definition.required?.slice() ?? U;
  if (definition.properties !== U) kept = keptJoin(kept, Object.keys(definition.properties));
  return keptJoin(kept, undeclaredReads(definition, 0));
};

// From `from` on: a composition member that becomes the base is read again
// only by the keywords applied after its own.
const undeclaredReads = (jsonSchema: JSONSchemaT, from: number): Kept => {
  let kept: Kept = U;
  for (const key of readsWholeInstance.slice(from)) {
    const value = (jsonSchema as Record<string, unknown>)[key];
    if (value === U) continue;
    // A count the declared fields alone can reach reads no other key.
    if (key === "minProperties") {
      if ((value as number) > Object.keys(jsonSchema.properties ?? {}).length) return true;
      continue;
    }
    if (Array.isArray(value)) for (const member of value) kept = keptJoin(kept, keysRead(member));
    else if (key === "not" || key === "if") kept = keptJoin(keptJoin(kept, keysRead(value as JSONSchemaDefinition)), keptJoin(keysRead(jsonSchema.then), keysRead(jsonSchema.else)));
    else
      for (const name in value as Record<string, unknown>) {
        const dependency = (value as Record<string, unknown>)[name];
        kept = keptJoin(keptJoin(kept, [name]), Array.isArray(dependency) ? dependency : keysRead(dependency as JSONSchemaDefinition));
      }
  }
  return kept;
};

const withoutLayeredKeywords = (
  jsonSchema: JSONSchemaT,
  type: JSONSchemaTypeName
): JSONSchemaT => {
  const base = { ...jsonSchema, type };
  for (let idx = 0; idx < layeredKeywords.length; idx++) {
    delete (base as Record<string, unknown>)[layeredKeywords[idx]!];
  }
  return base;
};

const objectSchema = (
  properties: Record<string, Internal>,
  additionalItems: Internal | "strip" | "strict"
): Internal => {
  const schema = baseSchema(
    objectTag,
    Object.values(properties).every((child) => !!child.sr) &&
      (typeof additionalItems === "string" || !!additionalItems.sr),
    objectDecoder
  );
  // fromJSONSchema wraps absent keys in `option` first. `required` is then the
  // non-optional properties in declaration order, not the document's `required`
  // array (different order, and only the same set once those wraps are done).
  // `S.merge` filters the same way; `S.schema` still lists every key.
  schema.required = Object.keys(properties).filter((key) => !isOptional(properties[key]!));
  schema.properties = properties;
  schema.additionalItems = additionalItems;
  return schema;
};

// A document may describe an empty range - `{minimum: 5, maximum: 1}`, or a
// bound past int32's edge. That is legal JSON Schema with no inhabitants, so
// it has to load, where the same bounds written by hand are a caller bug that
// the public bound panics on. Reading that panic as `never` is what lets this
// file use the real bounds instead of restating when they conflict. Scoped to
// one application so an unrelated panic still escapes, as does a SuryError
// (a malformed bound value, say).
const applyBound = (
  schema: Internal,
  bound: (schema: Internal, value: number) => Internal,
  value: number
): Internal => {
  // Already empty - a further bound can only panic on it and land back here.
  if (schema.type === neverTag) {
    return schema;
  }
  try {
    return bound(schema, value);
  } catch (exn) {
    if (exn && (exn as { s?: symbol }).s === errorSymbol) throw exn;
    return never_;
  }
};

// What a whole `fromJSONSchema` call shares: `$ref` is a JSON Pointer resolved
// from the document's root wherever it appears, so the nested calls need the
// root and each other's work, not just their own subschema.
type RefContext = {
  root: JSONSchemaDefinition;
  refSiblings: boolean;
  // pointer -> the ref schema minted for it, before its target is built. A
  // pointer reached again while its own target is still building is a cycle,
  // and finds this instead of recursing forever.
  ph: Record<string, Internal>;
  // pointer -> the built target, once building finished
  built: Record<string, Internal>;
  // The pointers a cycle actually came back to. Only those become `$defs`
  // entries; a `$ref` to a finite shape inlines it, so the generated code
  // pays for a call per value only where recursion makes one unavoidable.
  cyc: Record<string, true>;
  defs: Record<string, Internal>;
  // Def names already taken. `JSON` is how `S.json` is recognised (the
  // renderer's `{}`, eq.ts), and `S.json`'s own `$defs` is folded into these,
  // so a document's own `JSON` is renamed rather than read back as `S.json` or
  // overwritten by it.
  names: Record<string, true>;
};

const refError = (reason: string): never => {
  throw new SuryError({
    code: "invalid_operation",
    path: pathEmpty,
    reason,
  });
};

const B_compilePattern = (source: string): RegExp => {
  try {
    return new RegExp(source, "u");
  } catch {
    try {
      return new RegExp(source);
    } catch {
      return refError(`Invalid JSON Schema pattern: ${JSON.stringify(source)}`);
    }
  }
};

// RFC 6901: `~1` is `/` and `~0` is `~`, in that order, and the fragment may
// arrive percent-encoded.
const unescapePointer = (segment: string): string => {
  // A raw `%` that isn't valid percent-encoding ("50%") is common in real
  // documents; take the segment literally rather than letting a URIError
  // escape past the SuryError contract. Literally, not replacement-char
  // substituted the way a non-throwing decoder would: raw text can still match
  // the key the document wrote, `U+FFFD` never can. That rules out swapping in
  // a table-driven decoder here, whatever it saves on the throwing path.
  try {
    segment = decodeURIComponent(segment);
  } catch {}
  return segment.replace(/~1/g, "/").replace(/~0/g, "~");
};

const pointerTarget = (segments: string[], root: unknown): unknown => {
  let target = root;
  for (let i = 1; i < segments.length; i++) {
    target =
      target !== null && typeof target === "object"
        ? (target as Record<string, unknown>)[unescapePointer(segments[i]!)]
        : U;
  }
  return target;
};

const resolveRef = (ref: string, ctx: RefContext): Internal => {
  if (ctx.cyc[ref]) return ctx.ph[ref]!;
  const built = ctx.built[ref];
  if (built !== U) return built;
  const placeholder = ctx.ph[ref];
  if (placeholder !== U) {
    ctx.cyc[ref] = true;
    return placeholder;
  }

  const segments = ref.split("/");
  if (segments[0] !== "#") {
    refError(
      `Unsupported JSON Schema $ref: ${ref}. Only JSON Pointers into the same document (#/…) resolve - $id, $anchor and remote refs don't`
    );
  }
  const target = pointerTarget(segments, ctx.root);
  // A pointer that lands on a non-schema value (a string, `null`, an `enum`
  // array) must fail like a dangling one - falling through would hand the
  // untyped branch an accept-everything `S.json`.
  if (
    target === null ||
    (typeof target !== "object" && typeof target !== "boolean") ||
    Array.isArray(target)
  ) {
    refError(`Failed to resolve JSON Schema $ref: ${ref}`);
  }

  // The pointer's last segment is the name the document already uses for the
  // definition, so a JSON Schema round-trip keeps it. `#` points at
  // the document itself and has no segment to take. `/`, `~` and `%` can't
  // keep: the renderer publishes a definition under the raw suffix of its
  // `$ref`, so they'd come back out as a pointer that resolves to another key.
  const base =
    ref === "#"
      ? "Root"
      : unescapePointer(segments[segments.length - 1]!).replace(/[~/%]/g, "_");
  let name = base;
  let suffix = 2;
  while (ctx.names[name]) {
    name = base + suffix++;
  }
  ctx.names[name] = true;

  let def: Internal | undefined;
  const refSchema = baseSchema(refTag, false, recursiveDecoder);
  refSchema["$ref"] = `${defsPath}${name}`;
  refSchema.name = name;
  refSchema.definition = () => def;
  ctx.ph[ref] = refSchema;

  def = jsonDefinitionToSchema(target as JSONSchemaDefinition, ctx);
  // A cycle with no schema between the refs (`{"$ref": "#"}`, or A→B→A) builds
  // a def that is its own placeholder: nothing to compile, only recursion, and
  // compiling it would recurse forever. Comparing `$ref` rather than identity
  // also catches the placeholder coming back wrapped in a meta copy.
  if ((def as Record<string, unknown>)["$ref"] === refSchema["$ref"]) {
    refError(`Infinite JSON Schema $ref loop: ${ref}`);
  }
  ctx.built[ref] = def;
  if (ctx.cyc[ref]) {
    ctx.defs[name] = def;
    return refSchema;
  }
  // The target turned out finite, so the ref inlines and the minted schema is
  // discarded - release the name for a def that will actually occupy it.
  delete ctx.names[name];
  return def;
};

const jsonDefinitionToSchema = (
  definition: JSONSchemaDefinition,
  ctx: RefContext,
  kept?: Kept
): Internal =>
  typeof definition !== "boolean"
    ? fromJSONSchema(definition, ctx, kept)
    : definition
      ? json
      : never_;

type PatternProp = { re: RegExp; schema: Internal };

const compilePatternProperties = (
  patterns: Record<string, JSONSchemaDefinition>,
  ctx: RefContext
): PatternProp[] => {
  const keys = Object.keys(patterns);
  const compiled: PatternProp[] = [];
  for (let i = 0; i < keys.length; i++) {
    const source = keys[i]!;
    compiled.push({
      re: B_compilePattern(source),
      schema: jsonDefinitionToSchema(patterns[source]!, ctx),
    });
  }
  return compiled;
};

const patternMatches = (re: RegExp, key: string): boolean => {
  re.lastIndex = 0;
  return re.test(key);
};

const keyMatchesPattern = (key: string, patterns: PatternProp[]): boolean => {
  for (let i = 0; i < patterns.length; i++) {
    if (patternMatches(patterns[i]!.re, key)) return true;
  }
  return false;
};

// The JSON rendering of a definition that only ever runs through
// `passesSchema` - a keyword whose constraint no Sury schema carries, so
// The JSON Schema of the built schema would return the shape the refinement sits
// on, not the keyword. The document's own text is the rendering, with one
// rewrite it can't skip: a `$ref` whose target turned out finite was inlined
// and has no `$defs` entry left to point at, so it expands here. Only a `$ref`
// the cycle detector kept survives as a pointer.
const assertionToJSONDefinition = (
  definition: JSONSchemaDefinition,
  schema: Internal,
  ctx: RefContext
): JSONSchemaDefinition => {
  const rewrite = (
    current: JSONSchemaDefinition,
    resolved?: Internal
  ): JSONSchemaDefinition => {
    if (typeof current === "boolean") return current;
    const ref = current["$ref"];
    if (ref !== U) {
      const siblings = { ...current };
      delete siblings["$ref"];
      if (!ctx.cyc[ref]) {
        const target = resolved ?? ctx.built[ref];
        if (target === U) return refError(`Failed to resolve JSON Schema $ref: ${ref}`);
        const expanded = inputJSONSchema(target);
        if (!ctx.refSiblings) return expanded;
        const rewritten = rewrite(siblings);
        return isAnyJSONSchema(rewritten)
          ? expanded
          : jsonSchemaMerge(expanded, { allOf: [rewritten] });
      }
      return jsonSchemaMerge(
        (ctx.refSiblings ? rewrite(siblings) : {}) as JSONSchemaT,
        { $ref: ctx.ph[ref]!["$ref"] }
      );
    }

    const output: JSONSchemaT = { ...current };
    delete output["$defs"];
    delete output.definitions;
    const rw = (child: JSONSchemaDefinition) => rewrite(child);
    if (current.properties !== U) {
      output.properties = Object.fromEntries(
        Object.entries(current.properties).map(([key, child]) => [key, rw(child)])
      );
    }
    if (current.patternProperties !== U) {
      output.patternProperties = Object.fromEntries(
        Object.entries(current.patternProperties).map(([key, child]) => [key, rw(child)])
      );
    }
    if (current.dependentSchemas !== U) {
      output.dependentSchemas = Object.fromEntries(
        Object.entries(current.dependentSchemas).map(([key, child]) => [key, rw(child)])
      );
    }
    if (current.dependencies !== U) {
      const rewritten: Record<string, unknown> = {};
      for (const [key, dep] of Object.entries(current.dependencies)) {
        rewritten[key] = Array.isArray(dep) ? dep : rw(dep as JSONSchemaDefinition);
      }
      output.dependencies = rewritten;
    }
    if (current.items !== U) {
      output.items = Array.isArray(current.items) ? current.items.map(rw) : rw(current.items);
    }
    if (current.prefixItems !== U) output.prefixItems = current.prefixItems.map(rw);
    for (const k of [
      "additionalItems",
      "if",
      "then",
      "else",
      "not",
      "contains",
      "propertyNames",
    ] as const) {
      if (current[k] !== U) output[k] = rw(current[k]!) as never;
    }
    if (current.additionalProperties !== U) {
      const additionalProperties = rw(current.additionalProperties);
      if (isAnyJSONSchema(additionalProperties)) delete output.additionalProperties;
      else output.additionalProperties = additionalProperties;
    }
    for (const k of ["allOf", "anyOf", "oneOf"] as const) {
      if (current[k] !== U) output[k] = current[k]!.map(rw);
    }
    return output;
  };
  return rewrite(definition, schema);
};

const B_assert = (
  schema: Internal,
  test: (data: unknown) => boolean,
  message: string,
  overlay: JSONSchemaT
): Internal => extendJSONSchema(refineInput(schema, test, message), overlay);

const B_layer = (
  schema: Internal,
  definitions: JSONSchemaDefinition[],
  ctx: RefContext,
  keyword: "allOf" | "anyOf" | "oneOf",
  test: (schemas: Internal[], data: unknown) => boolean,
  message: string
): Internal => {
  const schemas = definitions.map((d) => jsonDefinitionToSchema(d, ctx));
  return B_assert(
    schema,
    (data) => test(schemas, data),
    message,
    {
      [keyword]: definitions.map((d, i) => assertionToJSONDefinition(d, schemas[i]!, ctx)),
    } as JSONSchemaT
  );
};

// @__NO_SIDE_EFFECTS__
export const fromJSONSchema = (
  jsonSchema: JSONSchemaDefinition,
  parentCtx?: RefContext,
  parentKept?: Kept
): Internal => {
  if (typeof jsonSchema === "boolean") return jsonSchema ? json : never_;
  const kept = keptJoin(parentKept, undeclaredReads(jsonSchema, 0));
  // Every nested call threads the caller's context; only the outermost one
  // owns the document, and only it publishes the `$defs` collected below.
  const uri = jsonSchema["$schema"];
  const ctx: RefContext =
    parentCtx !== U
      ? parentCtx
      : {
          root: jsonSchema,
          // JSON Schema only changed `$ref` from a replacement into an applicator
          // in the two date-named dialect families matched by this alternation.
          refSiblings:
            uri !== U &&
            /^https?:\/\/json-schema\.org\/draft\/20(?:19-09|20-12)\/schema#?$/.test(uri),
          ph: {},
          built: {},
          cyc: {},
          defs: {},
          names: { [jsonName]: true },
        };

  for (let i = 0; i < unsupportedKeywords.length; i++) {
    const keyword = unsupportedKeywords[i]!;
    if ((jsonSchema as Record<string, unknown>)[keyword] !== U) {
      refError(
        `Unsupported JSON Schema keyword: ${keyword}. Ignoring it would accept data the schema rejects - remove it, or express the constraint with S.refine on the result`
      );
    }
  }

  // The base type dispatch is mirrored by `JSONSchemaResolve` in
  // src/types/json.d.ts.
  let schema: Internal = json;
  if (jsonSchema["$ref"] !== U) {
    // Draft-07 and OpenAPI 3.0 ignore assertion siblings beside `$ref`;
    // draft-2019-09 and newer apply them. The root `$schema` selects the rule.
    schema = resolveRef(jsonSchema["$ref"], ctx);
    // A finite target is built once and shared, stripping what it doesn't
    // declare. Where a keyword reads more keys (beside the `$ref`, or from the
    // schema around it), it gets a build of its own, once per kept set.
    if (kept !== U && schema.type !== refTag) {
      const key = `${jsonSchema["$ref"]}\0${kept === true ? "" : kept.join("\0")}`;
      schema = ctx.built[key] ??= jsonDefinitionToSchema(
        pointerTarget(jsonSchema["$ref"].split("/"), ctx.root) as JSONSchemaDefinition,
        ctx,
        kept
      );
    }
    if (ctx.refSiblings) {
      const siblingKeywords: JSONSchemaT = {};
      // Every assertion keyword that may sit beside a `$ref`: the per-type ones
      // `keywordTypes` maps, plus the five that pick a type rather than
      // constrain one. Derived so the two can't drift, and built here rather
      // than at module scope - a top-level call is a side effect to esbuild,
      // which then pins both arrays into every export's bundle.
      const candidates = (
        [
          "type",
          "enum",
          "const",
          "format",
          "additionalItems",
          "uniqueItems",
          "contains",
          "minContains",
          "maxContains",
          "minProperties",
          "maxProperties",
          "propertyNames",
          "patternProperties",
          "dependentRequired",
          "dependentSchemas",
          "dependencies",
        ] as string[]
      ).concat(...keywordTypes.map(([, keywords]) => keywords));
      for (let idx = 0; idx < candidates.length; idx++) {
        const keyword = candidates[idx]!;
        const value = (jsonSchema as Record<string, unknown>)[keyword];
        if (value !== U) (siblingKeywords as Record<string, unknown>)[keyword] = value;
      }
      if (Object.keys(siblingKeywords).length) {
        const siblingSchema = jsonDefinitionToSchema(siblingKeywords, ctx);
        schema = B_assert(
          schema,
          (data: unknown) => passesSchema(data, siblingSchema),
          "Should pass the keywords adjacent to the $ref.",
          { allOf: [assertionToJSONDefinition(siblingKeywords, siblingSchema, ctx)] }
        );
      }
    }
  } else if (jsonSchema.type === "object") {
    const definitions = jsonSchema.properties;
    const hasPatterns = jsonSchema.patternProperties !== U;
    if (definitions === U) {
      const additional = jsonSchema.additionalProperties;
      const required = jsonSchema.required;
      if (additional === false && !hasPatterns) {
        // Nothing may appear, so a required key has nowhere to live.
        schema = required?.length ? never_ : objectSchema(Object.create(null), "strict");
      } else {
        schema = dict(
          additional === U ||
            additional === false ||
            isAnyJSONSchema(additional) ||
            hasPatterns
            ? json
            : jsonDefinitionToSchema(additional, ctx)
        );
        if (required?.length) {
          schema = extendJSONSchema(withRequired(schema, required), { required });
        }
        if (
          hasPatterns &&
          additional !== U &&
          additional !== false &&
          !isAnyJSONSchema(additional)
        ) {
          const extra = jsonDefinitionToSchema(additional, ctx);
          const patterns = compilePatternProperties(jsonSchema.patternProperties!, ctx);
          schema = refineInput(
            schema,
            (data: unknown) =>
              Object.keys(data as Record<string, unknown>).every(
                (key) =>
                  keyMatchesPattern(key, patterns) ||
                  passesSchema((data as Record<string, unknown>)[key], extra)
              ),
            "Should pass the additionalProperties schema."
          );
        }
      }
    } else {
      const additional = jsonSchema.additionalProperties;
      // A Sury object strips or rejects the keys it doesn't declare, so one
      // that has to keep keys it can't list is the dict below.
      if ((additional === false || (additional === U && kept !== true)) && !hasPatterns) {
        const properties: Record<string, Internal> = Object.create(null);
        const required = new Set(jsonSchema.required);
        for (const key of Object.keys(definitions)) {
          const definition = definitions[key]!;
          let property = jsonDefinitionToSchema(definition, ctx);
          if (!required.has(key)) {
            const defaultValue = typeof definition === "object" ? definition.default : U;
            property =
              defaultValue === U ? option(property) : withDefault(property, defaultValue);
          }
          properties[key] = property;
        }
        for (const key of required) {
          if (!(key in properties)) properties[key] = json;
        }
        if (additional === U && kept !== U && kept !== true) {
          for (const key of kept) if (!(key in properties)) properties[key] = option(json);
        }
        schema = objectSchema(properties, additional === false ? "strict" : "strip");
      } else {
        schema = dict(json);
        const propertyKeys = Object.keys(definitions);
        const propertySchemas = propertyKeys.map((key) => {
          const definition = definitions[key]!;
          const propertySchema = jsonDefinitionToSchema(definition, ctx);
          return [
            key,
            propertySchema,
            assertionToJSONDefinition(definition, propertySchema, ctx),
          ] as const;
        });
        schema = refineInput(
          schema,
          (data: unknown) =>
            propertySchemas.every(
              ([key, propertySchema]) =>
                !Object.hasOwn(data as object, key) ||
                passesSchema((data as Record<string, unknown>)[key], propertySchema)
            ),
          "Should pass every declared property schema."
        );
        let additionalSchema: Internal | undefined = U;
        let roundTripAdditional: JSONSchemaDefinition | undefined = U;
        if (additional !== U && additional !== false && !isAnyJSONSchema(additional)) {
          additionalSchema = jsonDefinitionToSchema(additional, ctx);
          roundTripAdditional = assertionToJSONDefinition(
            additional,
            additionalSchema,
            ctx
          );
        }
        if (roundTripAdditional !== U && isAnyJSONSchema(roundTripAdditional)) {
          additionalSchema = roundTripAdditional = U;
        }
        if (additionalSchema !== U) {
          const declaredKeys = new Set(propertyKeys);
          const patterns = hasPatterns
            ? compilePatternProperties(jsonSchema.patternProperties!, ctx)
            : [];
          schema = refineInput(
            schema,
            (data: unknown) =>
              Object.keys(data as Record<string, unknown>).every(
                (key) =>
                  declaredKeys.has(key) ||
                  keyMatchesPattern(key, patterns) ||
                  passesSchema((data as Record<string, unknown>)[key], additionalSchema)
              ),
            "Should pass the additionalProperties schema."
          );
        }
        if (jsonSchema.required?.length) {
          schema = withRequired(schema, jsonSchema.required);
        }
        const objectKeywords: JSONSchemaT = {
          properties: Object.fromEntries(
            propertySchemas.map(([key, , definition]) => [key, definition])
          ),
        };
        if (roundTripAdditional !== U)
          objectKeywords.additionalProperties = roundTripAdditional;
        else if (additional === false) objectKeywords.additionalProperties = false;
        if (jsonSchema.required !== U) objectKeywords.required = jsonSchema.required;
        schema = extendJSONSchema(schema, objectKeywords);
      }
    }
  } else if (jsonSchema.type === "array") {
    const prefixItems =
      jsonSchema.prefixItems !== U
        ? jsonSchema.prefixItems
        : Array.isArray(jsonSchema.items)
          ? jsonSchema.items
          : U;
    // A tuple carries its own arity, so it needs no `minItems`/`maxItems` pass;
    // every other array shape does.
    let pinned = false;
    if (prefixItems !== U) {
      const length = prefixItems.length;
      const minimum = jsonSchema.minItems ?? 0;
      const restDefinition =
        jsonSchema.prefixItems !== U
          ? Array.isArray(jsonSchema.items)
            ? true
            : (jsonSchema.items ?? true)
          : (jsonSchema.additionalItems ?? true);
      // `items: false` caps the length at the prefix, and so does a `maxItems`
      // landing inside it. A Sury tuple is the shape only when the bounds pin
      // the length to exactly the prefix - and when they cross, the document
      // describes an array no value can have, which is `never` rather than the
      // two contradictory length checks the bounds pass would emit.
      const maximum = Math.min(
        jsonSchema.maxItems ?? Infinity,
        restDefinition === false ? length : Infinity
      );
      if (minimum > maximum) {
        schema = never_;
      } else if (minimum === length && maximum === length) {
        pinned = true;
        const tupleItems = prefixItems.map((definition) =>
          jsonDefinitionToSchema(definition, ctx)
        );
        schema = baseSchema(arrayTag, tupleItems.every((item) => !!item.sr), arrayDecoder);
        schema.items = tupleItems;
        schema.additionalItems = "strict";
      } else {
        const prefixSchemas = prefixItems.map((definition) => jsonDefinitionToSchema(definition, ctx));
        const restSchema = restDefinition === true ? U : jsonDefinitionToSchema(restDefinition, ctx);
        const mapped = prefixItems.map((d, i) =>
          assertionToJSONDefinition(d, prefixSchemas[i]!, ctx)
        );
        const restDef =
          jsonSchema.prefixItems !== U ? jsonSchema.items : jsonSchema.additionalItems;
        const tupleKeywords: JSONSchemaT =
          jsonSchema.prefixItems !== U ? { prefixItems: mapped } : { items: mapped };
        if (restDef !== U && !Array.isArray(restDef)) {
          tupleKeywords[jsonSchema.prefixItems !== U ? "items" : "additionalItems"] =
            assertionToJSONDefinition(restDef, restSchema === U ? json : restSchema, ctx);
        }
        schema = B_assert(
          array(json),
          (data: unknown) => {
            const items = data as unknown[];
            const prefixLength = Math.min(items.length, prefixSchemas.length);
            for (let idx = 0; idx < prefixLength; idx++) {
              if (!passesSchema(items[idx], prefixSchemas[idx]!)) return false;
            }
            if (restSchema !== U) {
              for (let idx = prefixSchemas.length; idx < items.length; idx++) {
                if (!passesSchema(items[idx], restSchema)) return false;
              }
            }
            return true;
          },
          "Should pass the positional and additional item schemas.",
          tupleKeywords
        );
      }
    } else if (jsonSchema.items !== U) {
      const items = jsonSchema.items;
      schema = array(jsonDefinitionToSchema(items as JSONSchemaDefinition, ctx));
    } else {
      schema = array(json);
    }
    if (!pinned) {
      const minimum = jsonSchema.minItems;
      const maximum = jsonSchema.maxItems;
      if (B_invalidLengthRange(minimum, maximum)) {
        schema = never_;
      } else {
        if (minimum) schema = applyBound(schema, minLength, minimum);
        if (maximum !== U) schema = applyBound(schema, maxLength, maximum);
      }
    }
  } else if (Array.isArray(jsonSchema.type)) {
    const types = jsonSchema.type;
    schema = types.length
      ? union(
          types.map((type) =>
            fromJSONSchema(withoutLayeredKeywords(jsonSchema, type), ctx, kept)
          )
        )
      : never_;
  } else if (jsonSchema.type === "string") {
    schema =
      stringFormatSchemas[jsonSchema.format!] ||
      contentEncodingSchemas[jsonSchema.contentEncoding!] ||
      string;
    // The keyword counts code points, and so do `S.minLength`/`S.maxLength`.
    // A zero lower bound is kept: it is how a schema says a blank string is a
    // value, which the form codec reads.
    const minimum = jsonSchema.minLength;
    const maximum = jsonSchema.maxLength;
    if (B_invalidLengthRange(minimum, maximum)) {
      schema = never_;
    } else {
      if (minimum !== U) schema = applyBound(schema, minLength, minimum);
      if (maximum !== U) schema = applyBound(schema, maxLength, maximum);
    }
    if (jsonSchema.pattern !== U) {
      // `utcDateTime` publishes its regex beside `date-time`: the pair reads
      // back as that schema, not as the wide format plus a refinement.
      schema =
        schema === isoDateTime && jsonSchema.pattern === utcDateTime.pattern!.source
          ? utcDateTime
          : pattern(schema, B_compilePattern(jsonSchema.pattern));
    }
  } else if (
    jsonSchema.type === "integer" ||
    (jsonSchema.type === "number" && (jsonSchema.format === "int64" || jsonSchema.multipleOf === 1))
  ) {
    schema = toIntSchema(jsonSchema);
  } else if (jsonSchema.type === "number") {
    schema = withNumericBounds(float, jsonSchema);
  } else if (jsonSchema.type === "boolean") {
    schema = bool;
  } else if (jsonSchema.type === "null") {
    schema = schemaFactory(null);
  } else if (jsonSchema.type !== U) {
    refError(`Unsupported JSON Schema type: ${jsonSchema.type}`);
  } else {
    const schemas: Internal[] = [];
    let constrained = false;
    for (let i = 0; i < keywordTypes.length; i++) {
      const [type, keywords] = keywordTypes[i]!;
      const applies = keywords.some(
        (key) => (jsonSchema as Record<string, unknown>)[key] !== U
      );
      constrained ||= applies;
      schemas.push(
        fromJSONSchema(
          applies ? withoutLayeredKeywords(jsonSchema, type) : { type },
          ctx,
          kept
        )
      );
    }
    schema = constrained ? union([...schemas, bool, schemaFactory(null)]) : json;
  }

  // `const`/`enum` replace the base with native literals after filtering out
  // values that fail sibling assertions. The resulting runtime only needs the
  // literal checks; re-running the base for every parse would be redundant.
  if (jsonSchema["$ref"] === U) {
    if (jsonSchema.enum !== U) {
      const candidates = jsonSchema.enum
        .filter((candidate) => schema === json || passesSchema(candidate, schema))
        .map(primitiveToSchema);
      schema =
        candidates.length === 0
          ? never_
          : candidates.length === 1
            ? candidates[0]!
            : union(candidates);
    }
    if (jsonSchema.const !== U) {
      schema =
        schema === json || passesSchema(jsonSchema.const, schema)
          ? primitiveToSchema(jsonSchema.const)
          : never_;
    }
  }

  // Composition keywords constrain *in addition to* everything above - so they
  // layer on as refinements rather than replacing the shape. The exception is a
  // base nothing has constrained yet: intersecting with "any JSON" is the
  // member itself, so the member compiles natively instead, keeping the union
  // codegen and the per-member error a document with no sibling keywords
  // deserves. `schema === json` is exactly that test - every other branch
  // above, and `enum`/`const`, replace it.
  if (jsonSchema.allOf !== U) {
    const definitions = jsonSchema.allOf;
    if (definitions.length !== 0) {
      // Only a lone member: Sury has no intersection to compile two into.
      schema =
        schema === json && definitions.length === 1
          ? jsonDefinitionToSchema(
              definitions[0]!,
              ctx,
              keptJoin(parentKept, undeclaredReads(jsonSchema, 1))
            )
          : B_layer(
              schema,
              definitions,
              ctx,
              "allOf",
              (s, d) => s.every((item) => passesSchema(d, item)),
              "Should pass for all schemas of the allOf property."
            );
    }
  }
  if (jsonSchema.anyOf !== U) {
    const definitions = jsonSchema.anyOf;
    if (definitions.length === 0) {
      schema = never_;
    } else if (schema === json) {
      const members = definitions.map((d) =>
        jsonDefinitionToSchema(d, ctx, keptJoin(parentKept, undeclaredReads(jsonSchema, 2)))
      );
      schema = members.length === 1 ? members[0]! : union(members);
    } else {
      schema = B_layer(
        schema,
        definitions,
        ctx,
        "anyOf",
        (s, d) => s.some((item) => passesSchema(d, item)),
        "Should pass at least one schema according to the anyOf property."
      );
    }
  }
  if (jsonSchema.oneOf !== U) {
    const definitions = jsonSchema.oneOf;
    schema =
      definitions.length === 0
        ? never_
        : B_layer(
            schema,
            definitions,
            ctx,
            "oneOf",
            (s, d) => s.filter((item) => passesSchema(d, item)).length === 1,
            "Should pass exactly one schema according to the oneOf property."
          );
  }
  if (jsonSchema.not !== U) {
    const notSchema = jsonDefinitionToSchema(jsonSchema.not, ctx);
    schema = B_assert(
      schema,
      (data: unknown) => !passesSchema(data, notSchema),
      "Should NOT be valid against schema in the not property.",
      { not: assertionToJSONDefinition(jsonSchema.not, notSchema, ctx) }
    );
  }
  if (jsonSchema.if !== U) {
    // `then`/`else` default to "always passes" when absent.
    const ifSchema = jsonDefinitionToSchema(jsonSchema.if, ctx);
    const thenSchema = jsonSchema.then !== U ? jsonDefinitionToSchema(jsonSchema.then, ctx) : U;
    const elseSchema = jsonSchema.else !== U ? jsonDefinitionToSchema(jsonSchema.else, ctx) : U;
    const conditionalKeywords: JSONSchemaT = {
      if: assertionToJSONDefinition(jsonSchema.if, ifSchema, ctx),
    };
    if (jsonSchema.then !== U) {
      conditionalKeywords.then = assertionToJSONDefinition(jsonSchema.then, thenSchema!, ctx);
    }
    if (jsonSchema.else !== U) {
      conditionalKeywords.else = assertionToJSONDefinition(jsonSchema.else, elseSchema!, ctx);
    }
    schema = B_assert(
      schema,
      (data: unknown) => {
        const branch = passesSchema(data, ifSchema) ? thenSchema : elseSchema;
        return branch === U || passesSchema(data, branch);
      },
      "Should pass the if/then/else schema validation.",
      conditionalKeywords
    );
  }

  if (jsonSchema.minProperties !== U || jsonSchema.maxProperties !== U) {
    const min = jsonSchema.minProperties;
    const max = jsonSchema.maxProperties;
    schema = refineInput(
      schema,
      (data: unknown) => {
        if (!isJsonObject(data)) return true;
        const n = Object.keys(withoutUndefined(data) as object).length;
        return (min === U || n >= min) && (max === U || n <= max);
      },
      "Should have a property count within the JSON Schema bounds."
    );
    const propertyCount: JSONSchemaT = {};
    if (min !== U) propertyCount.minProperties = min;
    if (max !== U) propertyCount.maxProperties = max;
    schema = extendJSONSchema(schema, propertyCount);
  }

  if (jsonSchema.propertyNames !== U) {
    const names = jsonDefinitionToSchema(jsonSchema.propertyNames, ctx);
    schema = refineInput(
      schema,
      (data: unknown) =>
        !isJsonObject(data) ||
        Object.keys(data).every((key) => passesSchema(key, names)),
      "Should pass the propertyNames schema for every property."
    );
    schema = extendJSONSchema(schema, {
      propertyNames: assertionToJSONDefinition(jsonSchema.propertyNames, names, ctx),
    });
  }

  if (jsonSchema.dependentRequired !== U) {
    const deps = jsonSchema.dependentRequired;
    const keys = Object.keys(deps);
    schema = refineInput(
      schema,
      (data: unknown) => {
        if (!isJsonObject(data)) return true;
        for (let i = 0; i < keys.length; i++) {
          const key = keys[i]!;
          if (!Object.hasOwn(data, key)) continue;
          const required = deps[key]!;
          for (let j = 0; j < required.length; j++) {
            if (!Object.hasOwn(data, required[j]!)) return false;
          }
        }
        return true;
      },
      "Should contain every dependentRequired property."
    );
    schema = extendJSONSchema(schema, { dependentRequired: deps });
  }

  if (jsonSchema.dependentSchemas !== U) {
    const deps = jsonSchema.dependentSchemas;
    const keys = Object.keys(deps);
    const schemas = keys.map((key) => jsonDefinitionToSchema(deps[key]!, ctx));
    schema = refineInput(
      schema,
      (data: unknown) => {
        if (!isJsonObject(data)) return true;
        for (let i = 0; i < keys.length; i++) {
          if (Object.hasOwn(data, keys[i]!) && !passesSchema(data, schemas[i]!)) {
            return false;
          }
        }
        return true;
      },
      "Should pass every dependentSchemas schema."
    );
    const rewritten: Record<string, JSONSchemaDefinition> = {};
    for (let i = 0; i < keys.length; i++) {
      rewritten[keys[i]!] = assertionToJSONDefinition(deps[keys[i]!]!, schemas[i]!, ctx);
    }
    schema = extendJSONSchema(schema, { dependentSchemas: rewritten });
  }

  if (jsonSchema.dependencies !== U) {
    const deps = jsonSchema.dependencies;
    const keys = Object.keys(deps);
    const required: [string, string[]][] = [];
    const schemas: [string, Internal, JSONSchemaDefinition][] = [];
    for (let i = 0; i < keys.length; i++) {
      const key = keys[i]!;
      const dep = deps[key];
      if (Array.isArray(dep)) required.push([key, dep as string[]]);
      else {
        const definition = dep as JSONSchemaDefinition;
        schemas.push([key, jsonDefinitionToSchema(definition, ctx), definition]);
      }
    }
    schema = refineInput(
      schema,
      (data: unknown) => {
        if (!isJsonObject(data)) return true;
        for (let i = 0; i < required.length; i++) {
          const [key, need] = required[i]!;
          if (!Object.hasOwn(data, key)) continue;
          for (let j = 0; j < need.length; j++) {
            if (!Object.hasOwn(data, need[j]!)) return false;
          }
        }
        for (let i = 0; i < schemas.length; i++) {
          const [key, nested] = schemas[i]!;
          if (Object.hasOwn(data, key) && !passesSchema(data, nested)) return false;
        }
        return true;
      },
      "Should pass the dependencies keyword."
    );
    const rewritten: Record<string, unknown> = {};
    for (let i = 0; i < required.length; i++) {
      rewritten[required[i]![0]] = required[i]![1];
    }
    for (let i = 0; i < schemas.length; i++) {
      const [key, nested, definition] = schemas[i]!;
      rewritten[key] = assertionToJSONDefinition(definition, nested, ctx);
    }
    schema = extendJSONSchema(schema, { dependencies: rewritten });
  }

  if (jsonSchema.uniqueItems === true) {
    schema = refineInput(
      schema,
      (data: unknown) => !Array.isArray(data) || jsonItemsUnique(data),
      "Should have unique items."
    );
    schema = extendJSONSchema(schema, { uniqueItems: true });
  }

  if (jsonSchema.contains !== U) {
    const itemSchema = jsonDefinitionToSchema(jsonSchema.contains, ctx);
    const min = jsonSchema.minContains !== U ? jsonSchema.minContains : 1;
    const max = jsonSchema.maxContains;
    schema = refineInput(
      schema,
      (data: unknown) => {
        if (!Array.isArray(data)) return true;
        let n = 0;
        for (let i = 0; i < data.length; i++) {
          if (passesSchema(data[i], itemSchema)) n++;
        }
        return n >= min && (max === U || n <= max);
      },
      "Should satisfy the contains keyword."
    );
    const containsKeywords: JSONSchemaT = {
      contains: assertionToJSONDefinition(jsonSchema.contains, itemSchema, ctx),
    };
    if (jsonSchema.minContains !== U) containsKeywords.minContains = jsonSchema.minContains;
    if (max !== U) containsKeywords.maxContains = max;
    schema = extendJSONSchema(schema, containsKeywords);
  }

  if (jsonSchema.patternProperties !== U) {
    const patterns = jsonSchema.patternProperties;
    const sources = Object.keys(patterns);
    const compiled = compilePatternProperties(patterns, ctx);
    schema = refineInput(
      schema,
      (data: unknown) => {
        if (!isJsonObject(data)) return true;
        const keys = Object.keys(data);
        for (let i = 0; i < keys.length; i++) {
          const key = keys[i]!;
          const value = data[key];
          for (let j = 0; j < compiled.length; j++) {
            const pattern = compiled[j]!;
            if (patternMatches(pattern.re, key) && !passesSchema(value, pattern.schema)) {
              return false;
            }
          }
        }
        return true;
      },
      "Should pass every matching patternProperties schema."
    );
    if (jsonSchema.additionalProperties === false) {
      const declared = new Set(Object.keys(jsonSchema.properties ?? {}));
      schema = refineInput(
        schema,
        (data: unknown) => {
          if (!isJsonObject(data)) return true;
          const keys = Object.keys(data);
          for (let i = 0; i < keys.length; i++) {
            const key = keys[i]!;
            if (!declared.has(key) && !keyMatchesPattern(key, compiled)) return false;
          }
          return true;
        },
        "Should not have additional properties."
      );
      schema = extendJSONSchema(schema, { additionalProperties: false });
    }
    const rewritten: Record<string, JSONSchemaDefinition> = {};
    for (let i = 0; i < sources.length; i++) {
      rewritten[sources[i]!] = assertionToJSONDefinition(
        patterns[sources[i]!]!,
        compiled[i]!.schema,
        ctx
      );
    }
    schema = extendJSONSchema(schema, { patternProperties: rewritten });
  }

  // OpenAPI 3.0's `nullable` widens whatever the rest of the document
  // describes, so it wraps the finished schema instead of re-entering the
  // dispatch with `nullable: false`: re-entering applies every keyword below
  // the base twice, and lets `enum`/`const` replace the very schema `null` was
  // added to. Mirrored by `JSONSchemaResolve` in src/types/json.d.ts, which
  // likewise unions `null` onto the fully resolved type. Skipped for an
  // unconstrained base, which already admits `null`.
  if (jsonSchema.nullable && schema !== json) {
    schema = null_(schema);
  }

  if (jsonSchema.default !== U) {
    schema = extendJSONSchema(schema, { default: jsonSchema.default });
  }

  if (
    jsonSchema.description !== U ||
    jsonSchema.deprecated !== U ||
    jsonSchema.examples !== U ||
    jsonSchema.title !== U
  ) {
    schema = meta(schema, {
      title: jsonSchema.title,
      description: jsonSchema.description,
      deprecated: jsonSchema.deprecated,
      examples: jsonSchema.examples,
    });
  }

  // The document's cycles, named on the outermost schema for reading the way
  // `S.recursive` names its own. `cyc` rather than `defs`, which also holds
  // unrelated defs: what decides whether it needs `$defs` is whether the
  // document had a cycle to name. `S.json` names itself through a `$defs` of
  // its own, so fold rather than replace.
  if (parentCtx === U && Object.keys(ctx.cyc).length !== 0) {
    schema = copySchema(schema);
    if (schema["$defs"] !== U) Object.assign(ctx.defs, schema["$defs"]);
    schema["$defs"] = ctx.defs;
  }

  return schema;
}


