<script lang="ts" setup>
  import { computed, nextTick, ref, watch } from 'vue';
  import { storeToRefs } from 'pinia';
  import { useProverStore } from '@/proverLink/proverStore';
  import BoxVarsShow from '@/boxes/BoxVarsShow.vue';
  import FormattedForm from '@/formulas/FormattedForm.vue';
  import { useProblemEditorStore } from './problemEditorStore';
  import { fieldStatus } from './problemTexts';
  import ProblemTextField from './ProblemTextField.vue';

  const editorStore = useProblemEditorStore();
  const proverStore = useProverStore();
  const {
    isOpen,
    name,
    boxText,
    formulaText,
    validation,
    pendingValidationId,
    status,
    canUseProblem,
    isRunUnderway,
  } = storeToRefs(editorStore);

  const dialog = ref<HTMLElement | null>(null);

  // focus the dialog when it opens, so that Escape and Ctrl+Enter work straight away
  watch(isOpen, async (open) => {
    if (open) {
      await nextTick();
      dialog.value?.focus();
    }
  });

  const exampleNames = computed(() => proverStore.exampleProblemsList.map(([n]) => n));
  const selectedExample = ref('');

  function onExampleSelected() {
    const example = selectedExample.value;
    selectedExample.value = '';
    if (!example) return;
    if (
      editorStore.hasUnsavedEdits
      && !window.confirm('Replace the current texts with the example?')
    ) {
      return;
    }
    editorStore.loadExample(example);
  }

  // diagnostics are shown only for a validation the prover has answered
  const boxDiagnostics = computed(() => validation.value?.response.boxDiagnostics ?? []);
  const formulaDiagnostics = computed(() => validation.value?.response.formulaDiagnostics ?? []);
  const boxStatus = computed(() => fieldStatus(status.value, boxDiagnostics.value));
  const formulaStatus = computed(() => fieldStatus(status.value, formulaDiagnostics.value));

  const errorCount = computed(
    () =>
      [...boxDiagnostics.value, ...formulaDiagnostics.value].filter(
        (d) => d.severity === 'SeverityError',
      ).length,
  );
  const warningCount = computed(
    () =>
      [...boxDiagnostics.value, ...formulaDiagnostics.value].filter(
        (d) => d.severity === 'SeverityWarning',
      ).length,
  );

  const isValidating = computed(() => pendingValidationId.value !== null);

  // the parsed problem, shown so that the user can see how the texts were read
  const validatedResult = computed(() =>
    status.value === 'valid' ? (validation.value?.response.result ?? null) : null,
  );
  const previewBox = computed(() =>
    validatedResult.value ? proverStore.getBox(validatedResult.value.problem.scope) : undefined,
  );
  const previewForm = computed(() =>
    validatedResult.value
      ? proverStore.getForm(validatedResult.value.problem.constraint)
      : undefined,
  );

  const previewWidthLimit = computed(() => Math.round(window.innerWidth / 25));

  const useProblemTitle = computed(() => {
    if (canUseProblem.value) return '';
    if (isRunUnderway.value) return 'Wait for the run to finish';
    return 'Validate the texts first';
  });

  function plural(n: number, word: string): string {
    return `${n} ${word}${n === 1 ? '' : 's'}`;
  }
</script>

<template>
  <div v-if="isOpen">
    <div
      ref="dialog"
      class="modal d-block"
      tabindex="-1"
      role="dialog"
      aria-modal="true"
      aria-labelledby="problemEditorTitle"
      @keydown.esc="editorStore.close()"
      @keydown.ctrl.enter="editorStore.validate()"
    >
      <div class="modal-dialog modal-xl modal-dialog-scrollable">
        <div class="modal-content">
          <div class="modal-header">
            <h5 id="problemEditorTitle" class="modal-title">Problem</h5>
            <button
              type="button"
              class="btn-close"
              aria-label="Close"
              @click="editorStore.close()"
            ></button>
          </div>

          <div class="modal-body">
            <div class="row g-2 mb-3">
              <div class="col-md-6 d-flex align-items-baseline gap-2">
                <label for="problemName" class="form-label">Name</label>
                <input id="problemName" v-model="name" type="text" class="form-control" />
              </div>
              <div class="col-md-6">
                <select
                  v-model="selectedExample"
                  class="form-select"
                  aria-label="Load an example problem"
                  @change="onExampleSelected"
                >
                  <option value="">Load an example…</option>
                  <option v-for="n in exampleNames" :key="n" :value="n">{{ n }}</option>
                </select>
              </div>
            </div>

            <div class="row g-3">
              <div class="col-lg-4">
                <ProblemTextField
                  id="problemBoxText"
                  v-model="boxText"
                  label="Box"
                  placeholder="x in [0, 2]&#10;param eps = 0.1 in [0, 1]"
                  :diagnostics="boxDiagnostics"
                  :status="boxStatus"
                  :minRows="4"
                  :maxRows="15"
                />
              </div>
              <div class="col-lg-8">
                <ProblemTextField
                  id="problemFormulaText"
                  v-model="formulaText"
                  label="Formula"
                  placeholder="x + eps <= y and y <= z ==> x <= z"
                  :diagnostics="formulaDiagnostics"
                  :status="formulaStatus"
                  :minRows="6"
                  :maxRows="20"
                />
              </div>
            </div>

            <p class="small text-body-secondary mt-2 mb-0">
              Box: one variable per line, <code>x in [0, 2]</code>, or a parameter,
              <code>param eps = 0.1 in [0, 1]</code>. Formula: <code>+ - * /</code>,
              <code>sqrt( ) sin( ) cos( )</code>, <code>&lt; &lt;= = != &gt;= &gt;</code>,
              <code>not and or ==&gt;</code>, <code>if … then … else …</code>. Numbers are exact,
              such as <code>0.1</code> or <code>1/3</code>. <code>#</code> starts a comment.
            </p>

            <div class="mt-3" aria-live="polite">
              <span v-if="isValidating" class="text-body-secondary">
                <span class="spinner-border spinner-border-sm me-1" role="status"></span>Validating…
              </span>
              <span v-else-if="status === 'stale'" class="text-body-secondary">
                The texts have changed since they were validated.
              </span>
              <span v-else-if="status === 'invalid'" class="text-danger">
                {{ plural(errorCount, 'error')
                }}<template v-if="warningCount > 0"
                  >, {{ plural(warningCount, 'warning') }}</template
                >
              </span>
              <span v-else-if="status === 'valid'" class="text-success">
                Valid<template v-if="warningCount > 0"
                  >, {{ plural(warningCount, 'warning') }}</template
                >
              </span>
            </div>

            <div v-if="validatedResult" class="card mt-2">
              <div class="card-body">
                <h6 class="card-subtitle mb-2 text-body-secondary">As read by the prover</h6>
                <BoxVarsShow v-if="previewBox" :box="previewBox" />
                <div v-if="validatedResult.paramSpecs.length > 0" class="text-center small mb-2">
                  <span v-for="p in validatedResult.paramSpecs" :key="p.paramName" class="me-3">
                    parameter <span class="font-monospace">{{ p.paramName }}</span> =
                    {{ p.defaultValue }} in [{{ p.minValue }}, {{ p.maxValue }}]
                  </span>
                </div>
                <div class="d-flex justify-content-center">
                  <FormattedForm
                    :form="previewForm"
                    :inInfo="{ widthLimit: previewWidthLimit, couldBeFormType: 'IE' }"
                  />
                </div>
              </div>
            </div>
          </div>

          <div class="modal-footer">
            <button type="button" class="btn btn-secondary" @click="editorStore.close()">
              Cancel
            </button>
            <button
              type="button"
              class="btn btn-outline-primary"
              :disabled="isValidating"
              title="Ctrl+Enter"
              @click="editorStore.validate()"
            >
              Validate
            </button>
            <button
              type="button"
              class="btn btn-primary"
              :disabled="!canUseProblem"
              :title="useProblemTitle"
              @click="editorStore.useProblem()"
            >
              Use problem
            </button>
          </div>
        </div>
      </div>
    </div>
    <div class="modal-backdrop show"></div>
  </div>
</template>
