<script lang="ts" setup>
  import { computed, nextTick, ref, watch, type DeepReadonly } from 'vue';
  import { storeToRefs } from 'pinia';
  import type { PavingStats, RunStatus } from '@/proverLink/proverMessage';
  import { useProverStore, type RunInfo } from '@/proverLink/proverStore';
  import { useStepsStore } from '@/steps/stepsStore';
  import { getStepColour, getTruthColour } from '@/styling';
  import { useRunListStore } from './runListStore';
  import {
    formatSeconds,
    isUnderway,
    newestFirst,
    paramValuesSummary,
    settingsSummary,
    shownSteps,
  } from './runs';

  const runListStore = useRunListStore();
  const { isOpen, runBarMatchesShownRun } = storeToRefs(runListStore);
  const proverStore = useProverStore();
  const { runs, currentRunId, isRunUnderway } = storeToRefs(proverStore);
  const stepsStore = useStepsStore();
  const { stepsStats } = storeToRefs(stepsStore);

  const dialog = ref<HTMLElement | null>(null);

  // focus the dialog when it opens, so that Escape works straight away
  watch(isOpen, async (open) => {
    if (open) {
      await nextTick();
      dialog.value?.focus();
    }
  });

  const statusTexts: Record<RunStatus, string> = {
    RequestSent: 'Starting…',
    SolverRunning: 'Running…',
    SolverFinished: 'Finished',
    SolverFailed: 'Failed',
  };

  /** the percentages of a run: those of the steps store for the shown run while it is underway, otherwise the run's own */
  function runStats(run: DeepReadonly<RunInfo>): DeepReadonly<PavingStats> | null {
    if (run.runId === currentRunId.value && run.settings.sendSteps && isUnderway(run.status)) {
      return stepsStats.value ?? null;
    }
    return run.stats;
  }

  const rows = computed(() =>
    newestFirst(Object.values(runs.value)).map((run) => ({
      run,
      params: paramValuesSummary(run.paramValues),
      settings: settingsSummary(run.settings),
      startedAt: new Date(run.startedAt).toLocaleTimeString(),
      status: statusTexts[run.status],
      timing: run.timing
        ? `${formatSeconds(run.timing.wallSeconds)} (CPU ${formatSeconds(run.timing.cpuSeconds)})`
        : '',
      steps: run.settings.sendSteps ? String(shownSteps(run.steps).length) : 'no steps',
      stats: run.status === 'SolverFailed' ? null : runStats(run),
      isShown: run.runId === currentRunId.value,
      // the shown run can be shown again to set the run bar back to it, once the run bar has changed
      canShow: run.runId !== currentRunId.value || !runBarMatchesShownRun.value,
    })),
  );

  const statsColumns: Array<{ key: keyof PavingStats; label: string; colour: string }> = [
    { key: 'percentInner', label: 'Inner', colour: getTruthColour('CertainTrue') },
    { key: 'percentOuter', label: 'Outer', colour: getTruthColour('CertainFalse') },
    { key: 'percentGivenUp', label: 'GivenUp', colour: getTruthColour('TrueOrFalse') },
    { key: 'percentTodo', label: 'Todo', colour: getStepColour(null) },
  ];

  function show(runId: string) {
    if (runListStore.show(runId)) runListStore.close();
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
      aria-labelledby="runListTitle"
      @keydown.esc="runListStore.close()"
    >
      <div class="modal-dialog modal-xl modal-dialog-scrollable">
        <div class="modal-content">
          <div class="modal-header">
            <h5 id="runListTitle" class="modal-title">Runs</h5>
            <button
              type="button"
              class="btn-close"
              aria-label="Close"
              @click="runListStore.close()"
            ></button>
          </div>

          <div class="modal-body">
            <p class="small text-body-secondary">
              The runs of this page session, newest first. Reloading the page clears them.
              <span v-if="isRunUnderway" class="text-body-emphasis"
                >A run is underway: other runs can be shown when it has finished.</span
              >
            </p>
            <table class="table table-sm table-hover align-middle small mb-0">
              <thead>
                <tr>
                  <th scope="col">#</th>
                  <th scope="col">Problem</th>
                  <th scope="col">Settings</th>
                  <th scope="col">Started</th>
                  <th scope="col">Status</th>
                  <th scope="col" class="text-end">Steps</th>
                  <th
                    v-for="col in statsColumns"
                    :key="col.key"
                    scope="col"
                    class="text-end"
                    :style="{ backgroundColor: col.colour }"
                  >
                    {{ col.label }} %
                  </th>
                  <th scope="col"><span class="visually-hidden">Actions</span></th>
                </tr>
              </thead>
              <tbody>
                <tr
                  v-for="row in rows"
                  :key="row.run.runId"
                  :class="{ 'table-active': row.isShown }"
                  :data-run-seq="row.run.seq"
                >
                  <td class="fw-semibold">{{ row.run.seq }}</td>
                  <td>
                    <div>{{ row.run.problemName }}</div>
                    <div v-if="row.params" class="text-body-secondary">{{ row.params }}</div>
                  </td>
                  <td>{{ row.settings }}</td>
                  <td class="text-nowrap">{{ row.startedAt }}</td>
                  <td>
                    <div
                      :class="{ 'text-danger': row.run.status === 'SolverFailed' }"
                      :title="row.run.failure ?? undefined"
                    >
                      {{ row.status }}
                    </div>
                    <div class="text-body-secondary text-nowrap">{{ row.timing }}</div>
                  </td>
                  <td class="text-end">{{ row.steps }}</td>
                  <td v-for="col in statsColumns" :key="col.key" class="text-end">
                    {{ row.stats ? row.stats[col.key].toFixed(2) : '' }}
                  </td>
                  <td class="text-end">
                    <span v-if="!row.canShow" class="badge text-bg-secondary">shown</span>
                    <!-- a span around the disabled button, since a disabled button shows no tooltip -->
                    <span
                      v-else
                      :title="
                        isRunUnderway
                          ? 'Wait for the run to finish'
                          : row.isShown
                            ? 'Set the run bar back to this run'
                            : undefined
                      "
                      class="d-inline-block"
                    >
                      <button
                        type="button"
                        class="btn btn-outline-primary btn-sm py-0"
                        :disabled="isRunUnderway"
                        @click="show(row.run.runId)"
                      >
                        Show
                      </button>
                    </span>
                  </td>
                </tr>
              </tbody>
            </table>
          </div>

          <div class="modal-footer">
            <button type="button" class="btn btn-secondary" @click="runListStore.close()">
              Close
            </button>
          </div>
        </div>
      </div>
    </div>
    <div class="modal-backdrop show"></div>
  </div>
</template>
