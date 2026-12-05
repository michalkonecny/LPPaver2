import type { Diagnostic, ProblemValidatedResponse } from '@/proverLink/proverMessage';

/** a problem as the two texts of the problem editor */
export type EditorTexts = {
  boxText: string;
  formulaText: string;
};

export function sameTexts(t1: EditorTexts, t2: EditorTexts): boolean {
  return t1.boxText === t2.boxText && t1.formulaText === t2.formulaText;
}

/** the prover's answer to a validation, together with the texts it was given */
export type Validation = {
  texts: EditorTexts;
  response: ProblemValidatedResponse;
};

/**
 * - none: not validated yet
 * - stale: the texts have changed since the last validation
 * - valid: the last validation of the current texts found no errors (there may be warnings)
 * - invalid: the last validation of the current texts found errors
 */
export type ValidationStatus = 'none' | 'stale' | 'valid' | 'invalid';

export function validationStatus(
  validation: Validation | null,
  texts: EditorTexts,
): ValidationStatus {
  if (!validation) return 'none';
  if (!sameTexts(validation.texts, texts)) return 'stale';
  return validation.response.result ? 'valid' : 'invalid';
}

/** the status of one text field: neutral unless the last validation is of the current texts */
export function fieldStatus(
  status: ValidationStatus,
  diagnostics: Diagnostic[],
): 'neutral' | 'valid' | 'invalid' {
  if (status !== 'valid' && status !== 'invalid') return 'neutral';
  return diagnostics.some((d) => d.severity === 'SeverityError') ? 'invalid' : 'valid';
}

/**
 * Convert an offset in code points, as the prover counts characters, to an offset in UTF-16 code units,
 * as JavaScript strings and textarea selections count them.
 * The two differ only after characters outside the Basic Multilingual Plane, such as some emoji.
 */
export function codePointOffsetToUtf16(text: string, offset: number): number {
  let utf16 = 0;
  let codePoints = 0;
  for (const ch of text) {
    if (codePoints >= offset) break;
    utf16 += ch.length;
    codePoints++;
  }
  return utf16;
}

/** the number of rows for a textarea showing the text, with one spare row, within the given limits */
export function textRows(text: string, minRows: number, maxRows: number): number {
  const lines = text.split('\n').length;
  return Math.min(maxRows, Math.max(minRows, lines + 1));
}
