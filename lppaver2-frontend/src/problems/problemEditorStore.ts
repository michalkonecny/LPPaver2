import { defineStore } from 'pinia';
import { computed, ref, type Ref } from 'vue';
import { useProverStore } from '@/proverLink/proverStore';
import { useRunBarStore } from '@/runs/runBarStore';
import { useStepsStore } from '@/steps/stepsStore';
import type { ChosenProblem } from './problems';
import {
  sameTexts,
  validationStatus,
  type EditorTexts,
  type Validation,
  type ValidationStatus,
} from './problemTexts';

export const useProblemEditorStore = defineStore('problemEditor', () => {
  const proverStore = useProverStore();
  const stepsStore = useStepsStore();
  const runBarStore = useRunBarStore();

  const isOpen = ref(false);
  const name = ref('custom');
  const boxText = ref('');
  const formulaText = ref('');
  /** the texts as last loaded from an example or a used problem, to tell whether there are unsaved edits */
  const loadedTexts: Ref<EditorTexts> = ref({ boxText: '', formulaText: '' });
  /** the last validation the prover has answered */
  const validation: Ref<Validation | null> = ref(null);
  /** the id of the validation waiting for an answer, if any; answers to earlier ones are ignored */
  const pendingValidationId: Ref<string | null> = ref(null);
  /** the problem that runs are started with: the one last used, or that of the run last shown */
  const currentProblem: Ref<ChosenProblem | null> = ref(null);

  const texts = computed<EditorTexts>(() => ({
    boxText: boxText.value,
    formulaText: formulaText.value,
  }));

  const status = computed<ValidationStatus>(() => validationStatus(validation.value, texts.value));

  /** whether the texts differ from what was last loaded, so that loading an example would lose edits */
  const hasUnsavedEdits = computed(
    () =>
      !sameTexts(texts.value, loadedTexts.value)
      && (boxText.value.trim() !== '' || formulaText.value.trim() !== ''),
  );

  /** whether a run is underway; then the problem cannot be used, since that would switch the view away from the run */
  const isRunUnderway = computed(() => proverStore.isRunUnderway);

  const canUseProblem = computed(
    () => status.value === 'valid' && name.value.trim() !== '' && !isRunUnderway.value,
  );

  function open() {
    isOpen.value = true;
  }

  function close() {
    isOpen.value = false;
  }

  function loadTexts(newName: string, newTexts: EditorTexts) {
    name.value = newName;
    boxText.value = newTexts.boxText;
    formulaText.value = newTexts.formulaText;
    loadedTexts.value = { ...newTexts };
  }

  /** fill the editor with an example problem; returns false if there is no text for it */
  function loadExample(exampleName: string): boolean {
    const exampleTexts = proverStore.exampleTexts[exampleName];
    if (!exampleTexts) return false;
    loadTexts(exampleName, exampleTexts);
    return true;
  }

  async function validate() {
    const validationId = Math.random().toString(36).substring(2, 14);
    const validatedTexts = { ...texts.value };
    pendingValidationId.value = validationId;
    const response = await proverStore.validateProblem(
      validationId,
      validatedTexts.boxText,
      validatedTexts.formulaText,
    );
    // ignore the answer to a validation that has been superseded by a later one
    if (pendingValidationId.value !== validationId) return;
    pendingValidationId.value = null;
    validation.value = { texts: validatedTexts, response };
  }

  /**
   * Make the validated problem the one that runs are started with, with its default parameter values,
   * show its preview instead of a run, and close the editor.
   */
  function useProblem() {
    const result = validation.value?.response.result;
    if (!canUseProblem.value || !result) return;
    const chosen: ChosenProblem = {
      name: name.value.trim(),
      problem: result.problem,
      paramSpecs: result.paramSpecs,
      texts: { ...texts.value },
    };
    currentProblem.value = chosen;
    loadedTexts.value = { ...texts.value };
    runBarStore.resetParams(chosen.paramSpecs);
    proverStore.resetRunId();
    stepsStore.previewProblem(chosen.problem);
    close();
  }

  /**
   * Make a shown run's problem the one that runs are started with, without changing the view.
   * The editor's texts change to the problem's, unless they hold edits that have not been used, which are kept.
   */
  function restoreProblem(chosen: ChosenProblem) {
    currentProblem.value = chosen;
    if (!hasUnsavedEdits.value) loadTexts(chosen.name, chosen.texts);
  }

  return {
    isOpen,
    name,
    boxText,
    formulaText,
    validation,
    pendingValidationId,
    currentProblem,
    status,
    hasUnsavedEdits,
    canUseProblem,
    isRunUnderway,
    open,
    close,
    loadExample,
    validate,
    useProblem,
    restoreProblem,
  };
});
