import AbilityRule from './AbilityRule';
import AbilityRuleSet, { AbilityRuleSetSnapshot } from './AbilityRuleSet';
import AbilityPolicy, { AbilityPolicySnapshot } from './AbilityPolicy';
import { AbilityMatch, AbilityMatchType } from './AbilityMatch';

export type AbilityExplainConfig = {
  readonly type: AbilityExplainType;
  readonly name: string;
  readonly match: AbilityMatchType;
  readonly debugInfo?: string;
  readonly missingPaths?: readonly string[];
};

export type AbilityExplainJSON = {
  readonly type: AbilityExplainType;
  readonly name: string;
  readonly match: AbilityMatchType;
  readonly debugInfo?: string;
  readonly missingPaths?: readonly string[];
  readonly children: AbilityExplainJSON[];
};

export class AbilityExplain {
  readonly type: AbilityExplainType;
  readonly children: AbilityExplain[];
  readonly _name: string;
  readonly match: AbilityMatchType;
  readonly debugInfo?: string;
  readonly missingPaths?: readonly string[];

  constructor(config: AbilityExplainConfig, children: AbilityExplain[] = []) {
    this.type = config.type;
    this.children = children;
    this._name = config.name;
    this.match = config.match;
    this.debugInfo = config.debugInfo;
    this.missingPaths =
      config.missingPaths && config.missingPaths.length > 0 ? [...config.missingPaths] : undefined;
  }

  public get name() {
    const maxLength = 60;
    const stripped = this._name.substring(0, maxLength);
    const dots = stripped.length < this._name.length ? '...' : '';
    return `${stripped}${dots}`;
  }

  public toString(indentPrefix: string = '', isLast: boolean = true): string {
    const mark = AbilityExplain.markLabel(this.match);

    // колонка статуса
    const paddedStatus = `[${mark}]`.padEnd(15, ' ');

    // колонка типа
    const typeLabel =
      this.type === 'policy' ? 'POLICY' : this.type === 'ruleSet' ? 'RULESET' : 'RULE';

    const paddedType = typeLabel.padEnd(10, ' ');

    const branch = indentPrefix.length === 0 ? '' : isLast ? '└─ ' : '├─ ';

    let out = `${indentPrefix}${branch}${paddedStatus}${paddedType}${this.name}`;
    if (this.debugInfo) out += ` (${this.debugInfo})`;
    if (this.missingPaths) out += ` [missing context: ${this.missingPaths.join(', ')}]`;

    const nextIndent = indentPrefix + (isLast ? '   ' : '│  ');
    this.children.forEach((child, idx) => {
      out += '\n' + child.toString(nextIndent, idx === this.children.length - 1);
    });

    return out;
  }

  public static markLabel(match: AbilityMatchType): string {
    switch (match) {
      case AbilityMatch.match:
        return 'MATCH ✓';
      case AbilityMatch.mismatch:
        return 'MISMATCH ✗';
      case AbilityMatch.exceptMismatch:
        return 'EXCEPT ✗';
      case AbilityMatch.disabled:
        return 'DISABLED ⊘';
      default:
        // not evaluated (short-circuit)
        return 'SKIPPED …';
    }
  }

  public toJSON(): AbilityExplainJSON {
    return {
      type: this.type,
      name: this.name,
      match: this.match,
      ...(this.debugInfo === undefined ? {} : { debugInfo: this.debugInfo }),
      ...(this.missingPaths === undefined ? {} : { missingPaths: [...this.missingPaths] }),
      children: this.children.map(child => child.toJSON()),
    };
  }
}

export class AbilityExplainRule extends AbilityExplain {
  constructor(
    rule: AbilityRule,
    state: AbilityMatchType = rule.state,
    missingPaths: readonly string[] | undefined = rule.missingPaths,
  ) {
    super({
      type: 'rule',
      match: state,
      name: rule.name,
      debugInfo: `${rule.subject} ${rule.condition} ${
        rule.isResourcePath() ? String(rule.resource) : JSON.stringify(rule.resource)
      }`.trim(),
      ...(missingPaths && missingPaths.length > 0 ? { missingPaths } : {}),
    });
  }
}

export class AbilityExplainRuleSet extends AbilityExplain {
  constructor(ruleSet: AbilityRuleSet, snapshot?: AbilityRuleSetSnapshot) {
    const children: AbilityExplain[] = [
      ...ruleSet.rules.map((rule, idx) => {
        const missingPaths = snapshot
          ? (snapshot.ruleMissingPaths?.[idx] ?? [])
          : rule.missingPaths;

        return new AbilityExplainRule(
          rule,
          snapshot ? snapshot.rules[idx] : rule.state,
          missingPaths,
        );
      }),
      ...ruleSet.ruleSets.map(
        (nested, idx) => new AbilityExplainRuleSet(nested, snapshot?.ruleSets?.[idx]),
      ),
    ];
    super(
      {
        type: 'ruleSet',
        match: snapshot ? snapshot.state : ruleSet.state,
        name: ruleSet.isExcept ? `except ${ruleSet.name}` : ruleSet.name,
      },
      children,
    );
  }
}

export class AbilityExplainPolicy extends AbilityExplain {
  /**
   * @param policy - The policy to explain
   * @param snapshot - Evaluation state snapshot (see `AbilityPolicy.snapshot()`).
   * If omitted, the current state of the policy is used
   */
  constructor(policy: AbilityPolicy, snapshot?: AbilityPolicySnapshot) {
    const children = policy.ruleSet.map(
      (ruleSet, idx) => new AbilityExplainRuleSet(ruleSet, snapshot?.ruleSet[idx]),
    );

    super(
      {
        type: 'policy',
        name:
          policy.priority > -1
            ? `@priority ${policy.priority} <${policy.effect}> ${policy.name}`
            : `<${policy.effect}> ${policy.name}`,
        match: snapshot ? snapshot.state : policy.matchState,
      },
      children,
    );
  }
}

export type AbilityExplainType = 'policy' | 'rule' | 'ruleSet';
