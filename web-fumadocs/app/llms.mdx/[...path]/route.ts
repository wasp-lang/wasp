import { getLlmFilePaths, serveLlmFile } from "@/lib/llms";

export const revalidate = false;

export async function GET(
  _request: Request,
  { params }: RouteContext<"/llms.mdx/[...path]">,
): Promise<Response> {
  const { path } = await params;
  return serveLlmFile(`/${path.map(decodeURIComponent).join("/")}`);
}

export async function generateStaticParams() {
  const filePaths = await getLlmFilePaths();
  return filePaths.map((filePath) => ({
    path: filePath.slice(1).split("/"),
  }));
}
