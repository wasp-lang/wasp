import type { JSONOutput } from "typedoc";

type Type = JSONOutput.SomeType;
type Declaration = JSONOutput.DeclarationReflection;
type Signature = JSONOutput.SignatureReflection;
type TypeParameter = JSONOutput.TypeParameterReflection;

export type OnReference = (name: string, targetId: number) => void;

/** Prints TypeDoc's types as TypeScript code, and reports the references that it finds. */
export class TypePrinter {
  readonly #onReference: OnReference;

  constructor(onReference: OnReference) {
    this.#onReference = onReference;
  }

  print(type: Type | undefined): string {
    if (!type) return "unknown";
    switch (type.type) {
      case "intrinsic":
      case "unknown":
        return type.name;
      case "literal":
        return printLiteral(type.value);
      case "reference":
        return this.#printReference(type);
      case "array":
        return `${this.#printOperand(type.elementType)}[]`;
      case "union":
        return type.types.map((t) => this.#printOperand(t)).join(" | ");
      case "intersection":
        return type.types.map((t) => this.#printOperand(t)).join(" & ");
      case "tuple":
        return `[${(type.elements ?? []).map((t) => this.print(t)).join(", ")}]`;
      case "namedTupleMember": {
        const optionalMark = type.isOptional ? "?" : "";
        return `${type.name}${optionalMark}: ${this.print(type.element)}`;
      }
      case "optional":
        return `${this.#printOperand(type.elementType)}?`;
      case "rest":
        return `...${this.#printOperand(type.elementType)}`;
      case "typeOperator":
        return `${type.operator} ${this.#printOperand(type.target)}`;
      case "indexedAccess":
        return `${this.#printOperand(type.objectType)}[${this.print(type.indexType)}]`;
      case "query":
        return `typeof ${this.print(type.queryType)}`;
      case "inferred":
        return `infer ${type.name}`;
      case "conditional":
        return [
          `${this.#printOperand(type.checkType)} extends ${this.#printOperand(type.extendsType)}`,
          `? ${this.print(type.trueType)}`,
          `: ${this.print(type.falseType)}`,
        ].join(" ");
      case "predicate": {
        const target = type.targetType
          ? ` is ${this.print(type.targetType)}`
          : "";
        return `${type.asserts ? "asserts " : ""}${type.name}${target}`;
      }
      case "templateLiteral": {
        const tail = type.tail.map(
          ([tailType, text]) => `\${${this.print(tailType)}}${text}`,
        );
        return `\`${type.head}${tail.join("")}\``;
      }
      case "mapped":
        return this.#printMapped(type);
      case "reflection":
        return this.#printObject(type.declaration);
      default:
        throw new Error(`Unsupported type: ${JSON.stringify(type)}`);
    }
  }

  printParameters(signature: Signature): string {
    const parameters = (signature.parameters ?? []).map((parameter) => {
      const restMark = parameter.flags.isRest ? "..." : "";
      const optionalMark = isOptional(parameter) ? "?" : "";
      const name = getParameterName(parameter);
      return `${restMark}${name}${optionalMark}: ${this.print(parameter.type)}`;
    });
    return `(${parameters.join(", ")})`;
  }

  printTypeParameters(typeParameters: TypeParameter[] | undefined): string {
    if (!typeParameters?.length) return "";
    const printed = typeParameters.map((typeParameter) => {
      const constraint = typeParameter.type
        ? ` extends ${this.print(typeParameter.type)}`
        : "";
      const defaultType = typeParameter.default
        ? ` = ${this.print(typeParameter.default)}`
        : "";
      return `${typeParameter.name}${constraint}${defaultType}`;
    });
    return `<${printed.join(", ")}>`;
  }

  /** The type of a property, method or accessor. */
  printMember(member: Declaration): string {
    if (member.signatures) {
      return member.signatures
        .map((signature) => this.#printFunction(signature))
        .join(" & ");
    }
    return this.print(member.type ?? member.getSignature?.type);
  }

  #printReference(type: JSONOutput.ReferenceType): string {
    if (typeof type.target === "number" && type.target >= 0) {
      this.#onReference(type.name, type.target);
    }
    const typeArguments = type.typeArguments?.length
      ? `<${type.typeArguments.map((t) => this.print(t)).join(", ")}>`
      : "";
    return `${type.name}${typeArguments}`;
  }

  #printObject(declaration: Declaration): string {
    const {
      signatures = [],
      children = [],
      indexSignatures = [],
    } = declaration;
    const isFunction = signatures.length === 1 && children.length === 0;
    if (isFunction) return this.#printFunction(signatures[0]);

    const members = [
      ...signatures.map(
        (s) => `${this.printParameters(s)}: ${this.print(s.type)}`,
      ),
      ...indexSignatures.map((s) => {
        const [key] = s.parameters!;
        return `[${key.name}: ${this.print(key.type)}]: ${this.print(s.type)}`;
      }),
      ...children.map((child) => {
        const optionalMark = isOptional(child) ? "?" : "";
        return `${printKey(child.name)}${optionalMark}: ${this.printMember(child)}`;
      }),
    ];
    return members.length ? `{ ${members.join("; ")} }` : "{}";
  }

  #printFunction(signature: Signature): string {
    const typeParameters = this.printTypeParameters(signature.typeParameters);
    return `${typeParameters}${this.printParameters(signature)} => ${this.print(signature.type)}`;
  }

  #printMapped(type: JSONOutput.MappedType): string {
    const nameType = type.nameType ? ` as ${this.print(type.nameType)}` : "";
    const readonlyMark = { "+": "readonly ", "-": "-readonly " };
    const optionalMark = { "+": "?", "-": "-?" };
    const readonly = type.readonlyModifier
      ? readonlyMark[type.readonlyModifier]
      : "";
    const optional = type.optionalModifier
      ? optionalMark[type.optionalModifier]
      : "";
    const key = `${type.parameter} in ${this.print(type.parameterType)}${nameType}`;
    return `{ ${readonly}[${key}]${optional}: ${this.print(type.templateType)} }`;
  }

  /** Adds parentheses to types that would change meaning inside of another type. */
  #printOperand(type: Type): string {
    const printed = this.print(type);
    const isFunction =
      type.type === "reflection" &&
      /=>/.test(printed) &&
      !printed.startsWith("{");
    const isCompound = [
      "union",
      "intersection",
      "conditional",
      "typeOperator",
    ].includes(type.type);
    return isFunction || isCompound ? `(${printed})` : printed;
  }
}

export function isOptional(
  reflection: Declaration | JSONOutput.ParameterReflection,
): boolean {
  return Boolean(reflection.flags.isOptional || reflection.defaultValue);
}

/** TypeDoc names destructured parameters `__namedParameters`. */
export function getParameterName({ name }: { name: string }): string {
  return name.startsWith("__namedParameters") ? "options" : name;
}

function printKey(name: string): string {
  return /^[\w$]+$/.test(name) ? name : JSON.stringify(name);
}

function printLiteral(value: JSONOutput.LiteralType["value"]): string {
  const isBigInt = typeof value === "object" && value !== null;
  if (isBigInt) return `${value.negative ? "-" : ""}${value.value}n`;
  return JSON.stringify(value);
}
