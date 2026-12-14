import { expect, type Page, test } from "@playwright/test";
import { WASP_SERVER_URL } from "../playwright.config";
import { performLogin, setupTestUser } from "./auth";

test.describe("CRUD test", () => {
  const credentials = setupTestUser();

  test("crud list page", async ({ page }) => {
    await performLogin(page, credentials);
    await expect(page).toHaveURL("/");

    await page.goto("/crud");
    await expect(page.getByTestId("crud-tasks")).toBeVisible();

    // Create a task
    const taskDescription = "first task";
    await createTask(page, taskDescription);

    await expect(
      page.getByTestId("task-view").getByTestId("text"),
    ).toContainText(taskDescription);
    await expect(
      page.getByTestId("task-view").getByTestId("created-by"),
    ).toContainText(`Created by ${credentials.email}`);

    // Edit the task
    await page.getByRole("button", { name: "Edit" }).click();
    const editInput = page.getByTestId("edit-task-input");
    const newTaskDescription = "edited task";

    await expect(editInput).toHaveValue(taskDescription);
    await editInput.fill(newTaskDescription);
    await page.getByRole("button", { name: "Update task" }).click();
    await expect(
      page.getByTestId("task-view").getByTestId("text"),
    ).toContainText(newTaskDescription);
    await expect(
      page.getByTestId("task-view").getByTestId("created-by"),
    ).toContainText(`Created by ${credentials.email}`);

    // Delete the task
    page.on("dialog", async (dialog) => {
      expect(dialog.message()).toBe(
        "Are you sure you want to delete this task?",
      );
      await dialog.accept();
    });
    await page.locator("button").filter({ hasText: "Delete" }).click();
    await page.waitForLoadState("networkidle");

    await expect(
      page.getByTestId("task-view").getByTestId("text"),
    ).not.toBeVisible();
    await expect(
      page.getByTestId("task-view").getByTestId("created-by"),
    ).not.toBeVisible();
    await expect(page.getByTestId("no-tasks-message")).toBeVisible();
  });

  test("crud detail page", async ({ page }) => {
    await performLogin(page, credentials);
    await expect(page).toHaveURL("/");

    await page.goto("/crud");
    // Create a task
    await createTask(page, "second task");
    // Go to the detail page of the task
    await page.locator("a").filter({ hasText: "second task" }).click();
    await expect(page).toHaveURL(/\/crud\/\d+/);
    // Check if the task is displayed
    // await expect(page.locator("body")).toContainText("second task");
    await expect(page.getByTestId("task-detail-view")).toContainText(
      "second task",
    );
  });

  test("default create and update reject fields that aren't the entity's own", async ({
    page,
  }) => {
    await performLogin(page, credentials);
    await expect(page).toHaveURL("/");
    const authorization = await visitCrudPageAndGetAuthorization(page);

    const createResponse = await postToCrud(
      page,
      authorization,
      "taskVoteCreation/create",
      { userId: 0, task: { connect: { id: 0 } }, taskId: 0 },
    );
    expect(createResponse.status()).toBe(400);
    expect(await createResponse.json()).toEqual({
      message: "Only scalar entity fields are supported, got: task",
    });

    const updateResponse = await postToCrud(
      page,
      authorization,
      "tasks/update",
      { id: 0, description: "", votes: { set: [] }, isDone: true },
    );
    expect(updateResponse.status()).toBe(400);
    expect(await updateResponse.json()).toEqual({
      message: "Only scalar entity fields are supported, got: votes",
    });
  });

  test("default create accepts foreign keys", async ({ page }) => {
    await performLogin(page, credentials);
    await expect(page).toHaveURL("/");
    const authorization = await visitCrudPageAndGetAuthorization(page);

    await createTask(page, "task to vote for");
    await expect(page.getByTestId("task-view").first()).toBeVisible();
    const [task] = await getAllTasks(page, authorization);

    const createResponse = await postToCrud(
      page,
      authorization,
      "taskVoteCreation/create",
      { userId: task.user.id, taskId: task.id },
    );
    expect(createResponse.status()).toBe(200);
  });

  test("default create ignores inherited fields", async ({ page }) => {
    await performLogin(page, credentials);
    await expect(page).toHaveURL("/");
    const authorization = await visitCrudPageAndGetAuthorization(page);

    await createTask(page, "task to get the user from");
    await expect(page.getByTestId("task-view").first()).toBeVisible();
    const [task] = await getAllTasks(page, authorization);

    const nestedTaskDescription = "nested task";
    const connectUser = { connect: { id: task.user.id } };
    // A computed key keeps `__proto__` in the request body.
    const argsWithInheritedFields = {
      ["__proto__"]: {
        user: connectUser,
        task: {
          create: { description: nestedTaskDescription, user: connectUser },
        },
      },
    };
    await postToCrud(
      page,
      authorization,
      "taskVoteCreation/create",
      argsWithInheritedFields,
    );

    const tasks = await getAllTasks(page, authorization);
    const taskDescriptions = tasks.map(({ description }) => description);
    expect(taskDescriptions).not.toContain(nestedTaskDescription);
  });
});

async function visitCrudPageAndGetAuthorization(page: Page): Promise<string> {
  const getAllTasksRequest = page.waitForRequest(
    (request) =>
      request.method() === "POST" &&
      request.url() === `${WASP_SERVER_URL}/crud/tasks/get-all`,
  );
  await page.goto("/crud");
  const { authorization } = (await getAllTasksRequest).headers();
  return authorization;
}

function postToCrud(
  page: Page,
  authorization: string,
  crudOperationPath: string,
  args: unknown,
) {
  return page.request.post(`${WASP_SERVER_URL}/crud/${crudOperationPath}`, {
    headers: { authorization },
    data: { json: args },
  });
}

async function getAllTasks(
  page: Page,
  authorization: string,
): Promise<{ id: number; description: string; user: { id: number } }[]> {
  const response = await postToCrud(page, authorization, "tasks/get-all", {});
  return (await response.json()).json;
}

async function createTask(page: Page, description: string) {
  await page.getByRole("textbox").fill(description);
  await page.getByRole("button", { name: "Create task" }).click();
}
