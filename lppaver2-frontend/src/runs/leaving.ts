/** what closing or reloading the page would lose */
export type PageState = {
  /** the number of runs of this page session */
  runCount: number;
  /** whether the problem editor has edits that have not been used */
  hasUnsavedEdits: boolean;
};

/** whether closing or reloading the page would lose runs or edits, so that the browser should ask first */
export function hasSomethingToLose(state: PageState): boolean {
  return state.runCount > 0 || state.hasUnsavedEdits;
}

/**
 * Handle a beforeunload event: when there is something to lose, ask the browser to confirm leaving.
 * The browser then asks in its own words; a custom message is ignored by current browsers.
 */
export function confirmLeaving(
  event: Pick<BeforeUnloadEvent, 'preventDefault' | 'returnValue'>,
  state: PageState,
): void {
  if (!hasSomethingToLose(state)) return;
  event.preventDefault();
  // older browsers ask only when returnValue is set
  event.returnValue = '';
}
