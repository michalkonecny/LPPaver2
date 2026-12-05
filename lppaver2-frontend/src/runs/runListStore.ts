import { defineStore } from 'pinia';
import { ref } from 'vue';

/** whether the run list is open */
export const useRunListStore = defineStore('runList', () => {
  const isOpen = ref(false);

  function open() {
    isOpen.value = true;
  }

  function close() {
    isOpen.value = false;
  }

  return { isOpen, open, close };
});
