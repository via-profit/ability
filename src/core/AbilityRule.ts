import { AbilityMatch, AbilityMatchType } from './AbilityMatch';
import {
  AbilityCondition,
  AbilityConditionLiteral,
  AbilityConditionType,
  toLiteral,
} from './AbilityCondition';
import { AbilityHash } from './AbilityHash';

/**
 * How the right side of the rule should be interpreted:
 * - `value` – literal value (quoted string, number, boolean, null, array)
 * - `path` – dot-notation path to the resource or environment (`user.id`, `env.ip`)
 */
export type AbilityRuleResourceType = 'value' | 'path';

export type AbilityRuleConfig = {
  readonly id?: string | null;
  readonly name?: string | null;
  readonly description?: string | null;

  /**
   * Subject key path like a 'user.name'
   */
  readonly subject: string;
  /**
   * Resource key path like a 'user.name' or value
   */
  readonly resource: string | number | boolean | null | (string | number | boolean | null)[];

  /**
   * Interpretation of the `resource` field.
   * If omitted, a string containing a dot is treated as a path (legacy behavior)
   */
  readonly resourceType?: AbilityRuleResourceType;

  readonly condition: AbilityConditionType;

  readonly disabled?: boolean;
};

export type AbilityRuleConstructorProps = Omit<AbilityRuleConfig, 'condition'> & {
  readonly condition: AbilityConditionType;
};

/**
 * Represents a rule that defines a condition to be checked against a subject and resource.
 */
export class AbilityRule<Resources extends object = object, Environment extends object = object> {
  /**
   * Subject key path like a 'user.name'
   */
  public subject: string;
  /**
   * Resource key path like a 'user.name' or value
   */
  public resource: AbilityRuleConfig['resource'];

  /**
   * Interpretation of the `resource` field: literal value or path
   */
  public resourceType: AbilityRuleResourceType;

  public condition: AbilityConditionType;
  public description?: string | null;
  public state: AbilityMatchType = AbilityMatch.pending;
  /**
   * Paths that could not be resolved in the context during the last check.
   * Filled only when the rule is mismatched, so the explanation can point
   * to the missing context instead of reporting a regular condition failure.
   */
  public missingPaths: readonly string[] = [];
  public disabled: boolean;

  private readonly _id: string | null;
  private _autoId: string | null = null;
  private _name: string | null;

  /**
   * Creates an instance of AbilityRule.
   * @param {string} params.id - The unique identifier of the rule.
   * @param {string} params.name - The name of the rule.
   * @param {AbilityCondition} params.condition - The condition to evaluate.
   * @param {string} params.subject - The subject of the rule.
   * @param {string} params.resource - The resource to compare against.
   * @param {string} params.resourceType - The resource interpretation (value or path).
   * @param {boolean} params.disabled - Disabling flag.
   * @param params
   */
  public constructor(params: AbilityRuleConstructorProps) {
    const { id, name, subject, resource, resourceType, condition, disabled, description } = params;
    this.description = description;
    this.disabled = typeof disabled === 'boolean' ? disabled : false;
    this.subject = subject;
    this.resource = resource;
    this.resourceType = resourceType ?? AbilityRule.inferResourceType(resource);
    this.condition = condition;
    this.state = this.disabled ? AbilityMatch.disabled : this.state;
    this._id = id || null;
    this._name = name || null;
  }

  /**
   * Unique identifier of the rule.
   * If it was not passed explicitly, it is generated from the rule content
   */
  public get id(): string {
    if (this._id) {
      return this._id;
    }

    if (!this._autoId) {
      this._autoId = `r_${this.hash().slice(0, 10)}`;
    }

    return this._autoId;
  }

  public get name(): string {
    return this._name || this.id;
  }

  public set name(value: string | null) {
    this._name = value;
  }

  /**
   * Legacy interpretation of the resource: a string containing a dot is a path
   */
  public static inferResourceType(
    resource: AbilityRuleConfig['resource'],
  ): AbilityRuleResourceType {
    return typeof resource === 'string' && resource.includes('.') ? 'path' : 'value';
  }

  /**
   * Returns true if the resource of this rule is a path to the resource or environment
   */
  public isResourcePath(): boolean {
    return this.resourceType === 'path' && typeof this.resource === 'string';
  }

  /**
   * Resets the evaluation state of the rule
   */
  public reset(): void {
    this.state = this.disabled ? AbilityMatch.disabled : AbilityMatch.pending;
    this.missingPaths = [];
  }

  public static isPrimitive(v: unknown): v is string | number | boolean | null {
    return typeof v === 'string' || typeof v === 'number' || typeof v === 'boolean' || v === null;
  }

  public static isNumber(v: unknown): v is number {
    return typeof v === 'number';
  }

  public static isString(v: unknown): v is string {
    return typeof v === 'string';
  }

  public static valueLen = (v: unknown): number | null =>
    this.isString(v) || Array.isArray(v) ? v.length : null;

  public static operatorHandlers = {
    [toLiteral(AbilityCondition.always)]: () => true,
    [toLiteral(AbilityCondition.defined)]: (a: unknown) => typeof a !== 'undefined',
    [toLiteral(AbilityCondition.not_defined)]: (a: unknown) => typeof a === 'undefined',
    [toLiteral(AbilityCondition.never)]: () => false,
    [toLiteral(AbilityCondition.equals)]: (a: unknown, b: unknown) => a === b,
    [toLiteral(AbilityCondition.not_equals)]: (a: unknown, b: unknown) => a !== b,
    [toLiteral(AbilityCondition.contains)]: (a: unknown, b: unknown) => {
      if (Array.isArray(a) && AbilityRule.isPrimitive(b)) {
        return a.includes(b);
      }
      if (Array.isArray(a) && Array.isArray(b)) {
        return a.some(v => b.includes(v));
      }
      return false;
    },
    [toLiteral(AbilityCondition.not_contains)]: (a: unknown, b: unknown) => {
      if (Array.isArray(a) && AbilityRule.isPrimitive(b)) {
        return !a.includes(b);
      }
      if (Array.isArray(a) && Array.isArray(b)) {
        return !a.some(v => b.includes(v));
      }
      return false;
    },
    [toLiteral(AbilityCondition.in)]: (a: unknown, b: unknown) => {
      if (AbilityRule.isPrimitive(a) && Array.isArray(b)) {
        return b.includes(a);
      }
      if (Array.isArray(a) && Array.isArray(b)) {
        return a.some(v => b.includes(v));
      }
      return false;
    },
    [toLiteral(AbilityCondition.not_in)]: (a: unknown, b: unknown) => {
      if (AbilityRule.isPrimitive(a) && Array.isArray(b)) {
        return !b.includes(a);
      }
      if (Array.isArray(a) && Array.isArray(b)) {
        return !a.some(v => b.includes(v));
      }
      return false;
    },
    [toLiteral(AbilityCondition.greater_than)]: (a: unknown, b: unknown) => {
      return AbilityRule.isNumber(a) && AbilityRule.isNumber(b) ? a > b : false;
    },
    [toLiteral(AbilityCondition.less_than)]: (a: unknown, b: unknown) => {
      return AbilityRule.isNumber(a) && AbilityRule.isNumber(b) ? a < b : false;
    },
    [toLiteral(AbilityCondition.greater_or_equal)]: (a: unknown, b: unknown) => {
      return AbilityRule.isNumber(a) && AbilityRule.isNumber(b) ? a >= b : false;
    },
    [toLiteral(AbilityCondition.less_or_equal)]: (a: unknown, b: unknown) => {
      return AbilityRule.isNumber(a) && AbilityRule.isNumber(b) ? a <= b : false;
    },
    [toLiteral(AbilityCondition.length_greater_than)]: (a: unknown, b: unknown) => {
      const alen = AbilityRule.valueLen(a);
      if (alen === null) {
        return false;
      }

      if (AbilityRule.isNumber(b)) {
        return alen > b;
      }

      const bLen = AbilityRule.valueLen(b);
      if (bLen !== null) {
        return alen > bLen;
      }

      return false;
    },
    [toLiteral(AbilityCondition.length_less_than)]: (a: unknown, b: unknown) => {
      const alen = AbilityRule.valueLen(a);
      if (alen === null) {
        return false;
      }

      if (AbilityRule.isNumber(b)) {
        return alen < b;
      }

      const bLen = AbilityRule.valueLen(b);
      if (bLen !== null) {
        return alen < bLen;
      }
      return false;
    },
    [toLiteral(AbilityCondition.length_equals)]: (a: unknown, b: unknown) => {
      const alen = AbilityRule.valueLen(a);
      if (alen === null) {
        return false;
      }
      if (AbilityRule.isNumber(b)) {
        return alen === b;
      }
      const bLen = AbilityRule.valueLen(b);
      if (bLen !== null) {
        return alen === bLen;
      }
      return false;
    },
    [toLiteral(AbilityCondition.empty)]: (a: unknown) => {
      return AbilityRule.valueLen(a) === 0;
    },
    [toLiteral(AbilityCondition.not_empty)]: (a: unknown) => {
      const len = AbilityRule.valueLen(a);
      return len !== null && len > 0;
    },
    [toLiteral(AbilityCondition.starts_with)]: (a: unknown, b: unknown) => {
      return AbilityRule.isString(a) && AbilityRule.isString(b) ? a.startsWith(b) : false;
    },
    [toLiteral(AbilityCondition.ends_with)]: (a: unknown, b: unknown) => {
      return AbilityRule.isString(a) && AbilityRule.isString(b) ? a.endsWith(b) : false;
    },
    [toLiteral(AbilityCondition.contains_all)]: (a: unknown, b: unknown) => {
      if (!Array.isArray(a)) {
        return false;
      }
      if (AbilityRule.isPrimitive(b)) {
        return a.includes(b);
      }
      if (Array.isArray(b)) {
        return b.length > 0 && b.every(v => a.includes(v));
      }
      return false;
    },
    [toLiteral(AbilityCondition.contains_any)]: (a: unknown, b: unknown) => {
      if (!Array.isArray(a)) {
        return false;
      }
      if (AbilityRule.isPrimitive(b)) {
        return a.includes(b);
      }
      if (Array.isArray(b)) {
        return b.some(v => a.includes(v));
      }
      return false;
    },
  } as {
    [K in AbilityConditionLiteral]: (a: unknown, b: unknown) => boolean;
  };

  /**
   * Check if the rule is matched
   * @param resource - The resource to check
   * @param environment
   */
  public check(resource: Resources | null, environment?: Environment): AbilityMatchType {
    if (this.disabled) {
      this.state = AbilityMatch.disabled;
      this.missingPaths = [];
      return this.state;
    }

    const [subjectValue, resourceValue] = this.extractValues(resource, environment);
    const handler = AbilityRule.operatorHandlers[toLiteral(this.condition)];
    // Two absent attributes are insufficient to establish equality between paths.
    const missingEqualityOperands =
      this.condition === AbilityCondition.equals &&
      this.isResourcePath() &&
      subjectValue === undefined &&
      resourceValue === undefined;
    const result = !missingEqualityOperands && handler(subjectValue, resourceValue);

    this.state = result ? AbilityMatch.match : AbilityMatch.mismatch;
    this.missingPaths = result
      ? []
      : [
          ...(this.subject && subjectValue === undefined ? [this.subject] : []),
          ...(this.isResourcePath() && resourceValue === undefined ? [String(this.resource)] : []),
        ];

    return this.state;
  }

  /**
   * Extract values from the resourceData
   * @param resourceData - The resourceData to extract values from
   * @param environment - Environment data
   */
  public extractValues(
    resourceData: Resources | null,
    environment?: Environment | null,
  ): [AbilityRuleConfig['resource'] | undefined, AbilityRuleConfig['resource'] | undefined] {
    // left side is always a path (empty for `always` / `never`)
    const subjectValue = this.subject
      ? this.resolvePath(this.subject, resourceData, environment)
      : undefined;

    // right side is a path only if it was declared as a path
    const resourceValue = this.isResourcePath()
      ? this.resolvePath(this.resource as string, resourceData, environment)
      : this.resource;

    return [subjectValue, resourceValue];
  }

  /**
   * Resolve the path in the environment (prefix `env.`) or in the resource data
   */
  private resolvePath(
    path: string,
    resourceData: Resources | null,
    environment?: Environment | null,
  ): AbilityRuleConfig['resource'] | undefined {
    if (path.startsWith('env.')) {
      return this.getDotNotationValue<AbilityRuleConfig['resource']>(environment, path.slice(4));
    }

    return this.getDotNotationValue<AbilityRuleConfig['resource']>(resourceData, path);
  }

  private static readonly _pathCache = new Map<
    string,
    (string | { prop: string; index: number })[]
  >();

  private static _parsePath(desc: string): (string | { prop: string; index: number })[] | undefined {
    const cached = AbilityRule._pathCache.get(desc);
    if (cached) return cached;

    const parts = desc.split('.');
    const segments: (string | { prop: string; index: number })[] = [];
    for (const part of parts) {
      if (!part.includes('[') && !part.includes(']')) {
        segments.push(part);
        continue;
      }

      const match = /^([^\[\]]+)\[(\d+)\]$/.exec(part);
      if (!match) return undefined;

      const index = Number(match[2]);
      if (!Number.isSafeInteger(index)) return undefined;

      segments.push({ prop: match[1], index });
    }

    if (AbilityRule._pathCache.size >= 1024) {
      AbilityRule._pathCache.clear();
    }
    AbilityRule._pathCache.set(desc, segments);
    return segments;
  }

  /**
   * Get the value of the object by dot notation
   * @param resource - The object to get the value from
   * @param desc - The dot notation string
   */
  public getDotNotationValue<T = unknown>(resource: unknown, desc: string): T | undefined {
    if (resource == null) {
      return undefined;
    }

    const segments = AbilityRule._parsePath(desc);
    if (!segments) return undefined;

    let current: unknown = resource;
    const hasOwn = Object.prototype.hasOwnProperty;

    for (const seg of segments) {
      const prop = typeof seg === 'string' ? seg : seg.prop;
      if (current == null || !hasOwn.call(current, prop)) {
        return undefined;
      }

      current = (current as Record<string, unknown>)[prop];
      if (typeof seg !== 'string') {
        if (!Array.isArray(current) || !hasOwn.call(current, seg.index)) {
          return undefined;
        }
        current = current[seg.index];
      }
    }
    return current as T;
  }

  public toString(): string {
    return `AbilityRule: ${this.name} condition: ${toLiteral(this.condition)} subject: "${this.subject?.toString()}" resource: "${this.resource?.toString()}"`;
  }

  public copyWith(
    props: Partial<{
      id: string | null;
      name: string | null;
      description: string | null;
      subject: string;
      resource: AbilityRuleConfig['resource'];
      resourceType: AbilityRuleResourceType;
      condition: AbilityConditionType;
      disabled: boolean;
    }>,
  ): AbilityRule<Resources, Environment> {
    const resource = props.resource !== undefined ? props.resource : this.resource;

    return new AbilityRule<Resources, Environment>({
      id: props.id !== undefined ? props.id : this._id,
      name: props.name !== undefined ? props.name : this._name,
      description: props.description !== undefined ? props.description : this.description,
      subject: props.subject ?? this.subject,
      resource,
      resourceType:
        props.resourceType ??
        (props.resource !== undefined
          ? AbilityRule.inferResourceType(resource)
          : this.resourceType),
      condition: props.condition ?? this.condition,
      disabled: props.disabled ?? this.disabled,
    });
  }

  public hash(): string {
    const parts: string[] = [];

    parts.push(`subject:${this.subject}`);
    parts.push(`resource:${JSON.stringify(this.resource)}`);
    parts.push(`resourceType:${this.resourceType}`);
    parts.push(`condition:${this.condition}`);
    parts.push(`disabled:${this.disabled}`);

    return AbilityHash.sha1(parts.join(';'));
  }

  static equals<Resources extends object = object, Environment extends object = object>(
    subject: string,
    resource: AbilityRuleConfig['resource'],
  ): AbilityRule<Resources, Environment> {
    return new AbilityRule<Resources, Environment>({
      condition: AbilityCondition.equals,
      subject,
      resource,
    });
  }

  static notEquals<Resources extends object = object, Environment extends object = object>(
    subject: string,
    resource: AbilityRuleConfig['resource'],
  ): AbilityRule<Resources, Environment> {
    return new AbilityRule<Resources, Environment>({
      condition: AbilityCondition.not_equals,
      subject,
      resource,
    });
  }

  static contains<Resources extends object = object, Environment extends object = object>(
    subject: string,
    resource: AbilityRuleConfig['resource'],
  ): AbilityRule<Resources, Environment> {
    return new AbilityRule<Resources, Environment>({
      condition: AbilityCondition.contains,
      subject,
      resource,
    });
  }

  static notContains<Resources extends object = object, Environment extends object = object>(
    subject: string,
    resource: AbilityRuleConfig['resource'],
  ): AbilityRule<Resources, Environment> {
    return new AbilityRule<Resources, Environment>({
      condition: AbilityCondition.not_contains,
      subject,
      resource,
    });
  }

  static notIn<Resources extends object = object, Environment extends object = object>(
    subject: string,
    resource: AbilityRuleConfig['resource'],
  ): AbilityRule<Resources, Environment> {
    return new AbilityRule<Resources, Environment>({
      condition: AbilityCondition.not_in,
      subject,
      resource,
    });
  }

  static in<Resources extends object = object, Environment extends object = object>(
    subject: string,
    resource: AbilityRuleConfig['resource'],
  ): AbilityRule<Resources, Environment> {
    return new AbilityRule<Resources, Environment>({
      condition: AbilityCondition.in,
      subject,
      resource,
    });
  }

  static notEqual<Resources extends object = object, Environment extends object = object>(
    subject: string,
    resource: AbilityRuleConfig['resource'],
  ): AbilityRule<Resources, Environment> {
    return new AbilityRule<Resources, Environment>({
      condition: AbilityCondition.not_equals,
      subject,
      resource,
    });
  }

  static lessThan<Resources extends object = object, Environment extends object = object>(
    subject: string,
    resource: AbilityRuleConfig['resource'],
  ): AbilityRule<Resources, Environment> {
    return new AbilityRule<Resources, Environment>({
      condition: AbilityCondition.less_than,
      subject,
      resource,
    });
  }

  static lessOrEqual<Resources extends object = object, Environment extends object = object>(
    subject: string,
    resource: AbilityRuleConfig['resource'],
  ): AbilityRule<Resources, Environment> {
    return new AbilityRule<Resources, Environment>({
      condition: AbilityCondition.less_or_equal,
      subject,
      resource,
    });
  }
  static moreThan<Resources extends object = object, Environment extends object = object>(
    subject: string,
    resource: AbilityRuleConfig['resource'],
  ): AbilityRule<Resources, Environment> {
    return new AbilityRule<Resources, Environment>({
      condition: AbilityCondition.greater_than,
      subject,
      resource,
    });
  }

  static moreOrEqual<Resources extends object = object, Environment extends object = object>(
    subject: string,
    resource: AbilityRuleConfig['resource'],
  ): AbilityRule<Resources, Environment> {
    return new AbilityRule<Resources, Environment>({
      condition: AbilityCondition.greater_or_equal,
      subject,
      resource,
    });
  }
}

export default AbilityRule;
