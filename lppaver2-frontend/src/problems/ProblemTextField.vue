<script lang="ts" setup>
  import { computed, ref } from 'vue';
  import type { Diagnostic } from '@/proverLink/proverMessage';
  import { codePointOffsetToUtf16, textRows } from './problemTexts';

  const props = defineProps<{
    id: string;
    label: string;
    placeholder: string;
    diagnostics: Diagnostic[];
    /** neutral before validation and after an edit; valid or invalid after validating the current text */
    status: 'neutral' | 'valid' | 'invalid';
    minRows: number;
    maxRows: number;
  }>();

  const text = defineModel<string>({ required: true });

  const textarea = ref<HTMLTextAreaElement | null>(null);

  const rows = computed(() => textRows(text.value, props.minRows, props.maxRows));

  const statusClass = computed(() => {
    switch (props.status) {
      case 'valid':
        return 'is-valid';
      case 'invalid':
        return 'is-invalid';
      default:
        return '';
    }
  });

  /** select the text a diagnostic is about, so that the user can see and fix it */
  function selectRange(d: Diagnostic) {
    const el = textarea.value;
    if (!el) return;
    const start = codePointOffsetToUtf16(text.value, d.range.startOffset);
    const end = codePointOffsetToUtf16(text.value, d.range.endOffset);
    el.focus();
    el.setSelectionRange(start, Math.max(start, end));
  }
</script>

<template>
  <div>
    <label :for="id" class="form-label fw-semibold">{{ label }}</label>
    <textarea
      :id="id"
      ref="textarea"
      v-model="text"
      class="form-control font-monospace"
      :class="statusClass"
      :rows="rows"
      :placeholder="placeholder"
      wrap="off"
      spellcheck="false"
    ></textarea>
    <ul
      v-if="diagnostics.length > 0"
      class="list-unstyled small mt-1 mb-0"
      :class="{ 'opacity-50': status === 'neutral' }"
    >
      <li v-for="(d, i) in diagnostics" :key="i">
        <a
          href="#"
          class="text-decoration-none"
          :class="d.severity === 'SeverityError' ? 'text-danger' : 'text-warning-emphasis'"
          @click.prevent="selectRange(d)"
        >
          <i
            class="bi me-1"
            :class="d.severity === 'SeverityError' ? 'bi-x-circle' : 'bi-exclamation-triangle'"
          ></i>
          <span class="font-monospace">{{ d.range.startLine }}:{{ d.range.startColumn }}</span>
          {{ d.message }}
        </a>
      </li>
    </ul>
  </div>
</template>
