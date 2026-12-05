<script setup lang="ts">
  import { computed, onBeforeUnmount, onMounted, reactive, ref } from 'vue';
  import { storeToRefs } from 'pinia';
  import { GridLayout, GridItem, type LayoutItem } from 'grid-layout-plus';
  import { useStepsStore } from './steps/stepsStore';
  import { useProverStore } from './proverLink/proverStore.ts';
  import { type FormOrExprHash } from './formulas/forms';
  import { useProblemEditorStore } from './problems/problemEditorStore';
  import { confirmLeaving } from './runs/leaving';
  import Paving2D from './paving2D/Paving2D.vue';
  import StepTree from './steps/StepTree.vue';
  import ProblemView from './ProblemView.vue';
  import FormExprPlot from './formulaExpPlot/FormExprPlot.vue';
  import Params from './Params.vue';
  import ProblemEditor from './problems/ProblemEditor.vue';
  import RunList from './runs/RunList.vue';

  const stepStore = useStepsStore();
  const proverStore = useProverStore();
  const problemEditorStore = useProblemEditorStore();
  const { focusedProblem, focusedProblemSubFormExpr, focusedExprValues } = storeToRefs(stepStore);

  const focusedScopeH = computed(() => focusedProblem.value?.scope ?? null);
  const focusedScopeBox = computed(() =>
    !focusedScopeH.value ? null : proverStore.getBox(focusedScopeH.value),
  );

  // The header (run bar) sits above the grid and is as tall as its content.
  // The grid's rows share the rest of the window height; they are recomputed
  // when the window is resized or the header changes height, eg when its controls wrap.
  const GRID_ROWS = 7;
  const GRID_MARGIN = 10; // grid-layout-plus's default margin between and around the items
  const MIN_ROW_HEIGHT = 40;

  const headerEl = ref<HTMLElement | null>(null);
  const gridEl = ref<HTMLElement | null>(null);
  const rowHeight = ref(MIN_ROW_HEIGHT);

  function updateRowHeight() {
    const grid = gridEl.value;
    if (!grid) return;
    const top = grid.getBoundingClientRect().top + window.scrollY;
    // the padding of #app below the grid
    const bottomPadding = grid.parentElement
      ? parseFloat(getComputedStyle(grid.parentElement).paddingBottom) || 0
      : 0;
    const available = window.innerHeight - top - bottomPadding;
    rowHeight.value = Math.max(
      MIN_ROW_HEIGHT,
      (available - (GRID_ROWS + 1) * GRID_MARGIN) / GRID_ROWS,
    );
  }

  // Closing or reloading the page drops the session's runs, on the server too, and the editor's texts,
  // so the browser asks first when there is something to lose.
  function onBeforeUnload(event: BeforeUnloadEvent) {
    confirmLeaving(event, {
      runCount: Object.keys(proverStore.runs).length,
      hasUnsavedEdits: problemEditorStore.hasUnsavedEdits,
    });
  }

  let headerObserver: ResizeObserver | null = null;
  onMounted(() => {
    updateRowHeight();
    window.addEventListener('resize', updateRowHeight);
    headerObserver = new ResizeObserver(updateRowHeight);
    if (headerEl.value) headerObserver.observe(headerEl.value);
    window.addEventListener('beforeunload', onBeforeUnload);
  });
  onBeforeUnmount(() => {
    window.removeEventListener('resize', updateRowHeight);
    headerObserver?.disconnect();
    window.removeEventListener('beforeunload', onBeforeUnload);
  });
  const stepTreeLayout = reactive<LayoutItem>({
    i: 'stepTree',
    x: 0,
    y: 0,
    w: 6,
    h: 3,
  });
  const paving2DLayout = reactive<LayoutItem>({
    i: 'paving2D',
    x: 0,
    y: 3,
    w: 6,
    h: 4,
  });
  const focusedPLayout = reactive<LayoutItem>({
    i: 'focusedP',
    x: 6,
    y: 0,
    w: 6,
    h: 3,
  });
  const focEPlotLayout = reactive<LayoutItem>({
    i: 'focEPlot',
    x: 6,
    y: 3,
    w: 6,
    h: 4,
  });

  const layout = reactive<LayoutItem[]>([
    stepTreeLayout,
    paving2DLayout,
    focusedPLayout,
    focEPlotLayout,
  ]);

  function onSubFormExprClicked(data: FormOrExprHash) {
    focusedProblemSubFormExpr.value = data;
  }
</script>

<template>
  <header ref="headerEl" class="border px-2 py-1" :style="{ margin: `0 ${GRID_MARGIN}px` }">
    <Params />
  </header>
  <div ref="gridEl">
    <GridLayout
      v-model:layout="layout"
      :colNum="12"
      :rowHeight="rowHeight"
      :margin="[GRID_MARGIN, GRID_MARGIN]"
      :isDraggable="true"
      :isResizable="true"
      :responsive="false"
      :useCssTransforms="true"
    >
      <GridItem
        key="stepTree"
        i="stepTree"
        :x="stepTreeLayout.x"
        :y="stepTreeLayout.y"
        :w="stepTreeLayout.w"
        :h="stepTreeLayout.h"
        :isDraggable="false"
      >
        <div class="border w-100 h-100" style="overflow-y: auto">
          <StepTree />
        </div>
      </GridItem>
      <GridItem
        key="paving2D"
        i="paving2D"
        :x="paving2DLayout.x"
        :y="paving2DLayout.y"
        :w="paving2DLayout.w"
        :h="paving2DLayout.h"
        :isDraggable="false"
      >
        <div class="border w-100 h-100" style="overflow-y: auto">
          <Paving2D :topProblem="stepStore.zoomedProblem" />
        </div>
      </GridItem>
      <GridItem
        key="focusedP"
        i="focusedP"
        :x="focusedPLayout.x"
        :y="focusedPLayout.y"
        :w="focusedPLayout.w"
        :h="focusedPLayout.h"
        :isDraggable="false"
      >
        <ProblemView
          :problem="focusedProblem"
          @click="onSubFormExprClicked"
          :highlightedSubFormExpr="focusedProblemSubFormExpr ?? undefined"
        />
      </GridItem>
      <GridItem
        key="focEPlot"
        i="focEPlot"
        :x="focEPlotLayout.x"
        :y="focEPlotLayout.y"
        :w="focEPlotLayout.w"
        :h="focEPlotLayout.h"
        :isDraggable="false"
      >
        <div class="border w-100 h-100" style="overflow-y: auto">
          <FormExprPlot
            v-if="focusedProblemSubFormExpr && focusedExprValues"
            :formOrExprHash="focusedProblemSubFormExpr"
            :box="focusedScopeBox ?? undefined"
            :exprValues="focusedExprValues"
          />
        </div>
      </GridItem>
    </GridLayout>
  </div>
  <!-- outside the grid, whose CSS transforms would confine the modals to a grid cell -->
  <ProblemEditor />
  <RunList />
</template>
