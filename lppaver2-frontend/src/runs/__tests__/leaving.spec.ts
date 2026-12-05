import { describe, expect, it, vi } from 'vitest';
import { confirmLeaving, hasSomethingToLose } from '../leaving';

describe('hasSomethingToLose', () => {
  it('is false on a fresh page', () => {
    expect(hasSomethingToLose({ runCount: 0, hasUnsavedEdits: false })).toBe(false);
  });

  it('is true when there is a run or an unused edit', () => {
    expect(hasSomethingToLose({ runCount: 1, hasUnsavedEdits: false })).toBe(true);
    expect(hasSomethingToLose({ runCount: 0, hasUnsavedEdits: true })).toBe(true);
    expect(hasSomethingToLose({ runCount: 3, hasUnsavedEdits: true })).toBe(true);
  });
});

function mkEvent() {
  return { preventDefault: vi.fn(), returnValue: 'unchanged' };
}

describe('confirmLeaving', () => {
  it('asks the browser to confirm when there is something to lose', () => {
    const event = mkEvent();
    confirmLeaving(event, { runCount: 1, hasUnsavedEdits: false });
    expect(event.preventDefault).toHaveBeenCalledOnce();
    expect(event.returnValue).toBe('');
  });

  it('leaves the event alone when there is nothing to lose', () => {
    const event = mkEvent();
    confirmLeaving(event, { runCount: 0, hasUnsavedEdits: false });
    expect(event.preventDefault).not.toHaveBeenCalled();
    expect(event.returnValue).toBe('unchanged');
  });
});
