import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import ts from 'typescript';

import AbilityTypeGenerator from '../../src/core/AbilityTypeGenerator';
import { AbilityDSLParser } from '../../src/parsers/dsl/AbilityDSLParser';

const getTypeDiagnostics = (source: string): readonly ts.Diagnostic[] => {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'ability-types-'));
  const file = path.join(dir, 'check.ts');

  try {
    fs.writeFileSync(file, source);
    const program = ts.createProgram([file], {
      strict: true,
      noEmit: true,
      target: ts.ScriptTarget.ES2022,
      module: ts.ModuleKind.ESNext,
      moduleResolution: ts.ModuleResolutionKind.Bundler,
      skipLibCheck: true,
      types: [],
    });

    return ts.getPreEmitDiagnostics(program);
  } finally {
    fs.rmSync(dir, { recursive: true, force: true });
  }
};

describe('AbilityDSLParser', () => {
  it('should parse a policy with two rule sets (all of and any of)', () => {
    const dsl = `
# @name can order update
permit permission.order.update if any:
  # @name authorized admin
  all of:
    # @name contains role admin
    user.roles contains 'admin'
    user.token is not null

  # @name if is developer
  any of:
    user.roles contains 'developer'
    user.logit is equals 'dev'
    
    
allow permission.order.create if any:
  never
`;

    const parser = new AbilityDSLParser(dsl);
    const policies = parser.parse();

    const defs = new AbilityTypeGenerator(policies).generateTypeDefs();

    expect(defs).toContain('  };');
  });

  it('requires the context object but keeps facts inside it optional', () => {
    const dsl = `
      permit permission.document.read if all:
        document.status equals 'ready'
        env.enabled is defined
    `;
    const policies = new AbilityDSLParser(dsl).parse();
    const defs = new AbilityTypeGenerator(policies).generateTypeDefs();
    const source = `
      ${defs}

      const withOptionalFacts: Resources['document.read'] = { document: {} };
      const withNullFact: Resources['document.read'] = { document: { status: null } };
      const withEmptyEnvironment: Environment['document.read'] = {};

      // @ts-expect-error a non-empty permission requires the context object
      const withoutContext: Resources['document.read'] = undefined;

      // @ts-expect-error a referenced resource must be present in the context
      const withoutResource: Resources['document.read'] = {};

      // @ts-expect-error a non-empty environment entry requires the object
      const withoutEnvironment: Environment['document.read'] = undefined;
    `;

    expect(getTypeDiagnostics(source)).toEqual([]);
  });
});
