import { describe, expect, it } from 'vitest';
import type { Diagnostic, ProblemValidatedResponse } from '@/proverLink/proverMessage';
import {
  codePointOffsetToUtf16,
  fieldStatus,
  textRows,
  validationStatus,
  type EditorTexts,
  type Validation,
} from '../problemTexts';

const texts: EditorTexts = { boxText: 'x in [0, 1]', formulaText: 'x <= 1' };

function diagnostic(severity: Diagnostic['severity']): Diagnostic {
  const range = {
    startOffset: 0,
    endOffset: 1,
    startLine: 1,
    startColumn: 1,
    endLine: 1,
    endColumn: 2,
  };
  return { severity, range, message: 'm' };
}

function validation(ok: boolean, validatedTexts: EditorTexts = texts): Validation {
  const response: ProblemValidatedResponse = {
    validationId: 'v',
    boxDiagnostics: [],
    formulaDiagnostics: ok ? [] : [diagnostic('SeverityError')],
    result: ok
      ? {
          problem: { scope: '1', constraint: '2' },
          paramSpecs: [],
          boxes: {},
          exprs: {},
          forms: {},
        }
      : null,
  };
  return { texts: validatedTexts, response };
}

describe('validationStatus', () => {
  it('is none before any validation', () => {
    expect(validationStatus(null, texts)).toBe('none');
  });

  it('is valid or invalid for a validation of the current texts', () => {
    expect(validationStatus(validation(true), texts)).toBe('valid');
    expect(validationStatus(validation(false), texts)).toBe('invalid');
  });

  it('is stale once either text has changed', () => {
    expect(validationStatus(validation(true), { ...texts, formulaText: 'x <= 2' })).toBe('stale');
    expect(validationStatus(validation(true), { ...texts, boxText: 'x in [0, 2]' })).toBe('stale');
  });
});

describe('fieldStatus', () => {
  it('is neutral unless the validation is current', () => {
    expect(fieldStatus('none', [])).toBe('neutral');
    expect(fieldStatus('stale', [diagnostic('SeverityError')])).toBe('neutral');
  });

  it('is invalid when the field has an error, valid otherwise, even with warnings', () => {
    expect(fieldStatus('invalid', [diagnostic('SeverityError')])).toBe('invalid');
    expect(fieldStatus('invalid', [])).toBe('valid');
    expect(fieldStatus('valid', [diagnostic('SeverityWarning')])).toBe('valid');
  });
});

describe('codePointOffsetToUtf16', () => {
  it('is the identity for text in the Basic Multilingual Plane', () => {
    expect(codePointOffsetToUtf16('x ≤ y ∧ z', 4)).toBe(4);
  });

  it('counts two code units for a character outside it', () => {
    // '𝑥' is one code point but two UTF-16 code units
    expect(codePointOffsetToUtf16('𝑥 <= 1', 1)).toBe(2);
    expect(codePointOffsetToUtf16('𝑥 <= 1', 3)).toBe(4);
  });

  it('stops at the end of the text', () => {
    expect(codePointOffsetToUtf16('ab', 10)).toBe(2);
  });
});

describe('textRows', () => {
  it('gives one spare row within the limits', () => {
    expect(textRows('a\nb\nc', 2, 10)).toBe(4);
    expect(textRows('a', 3, 10)).toBe(3);
    expect(textRows('a\n'.repeat(20), 3, 10)).toBe(10);
  });
});
