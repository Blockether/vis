export function readCatalog(onInput?: (file: string) => void): {
  catalogJson: string;
  routes: number;
  signatures: number;
  methods: number;
};
