export default function useBaseUrl(url: string): string {
  const isAbsolute = /^(https?:)?\//.test(url);
  return isAbsolute ? url : `/${url}`;
}
