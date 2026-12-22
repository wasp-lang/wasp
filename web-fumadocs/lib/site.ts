export const SITE_URL = "https://wasp.sh";
export const REPO_URL = "https://github.com/wasp-lang/wasp";

const EDIT_BASE_URL = `${REPO_URL}/edit/release/web`;

export function getEditUrl(editPath: string): string {
  return `${EDIT_BASE_URL}/${editPath}`;
}
