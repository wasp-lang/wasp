import { expect, type Page, test } from '@playwright/test'
import { generateRandomCredentials, performLogin, performSignup } from './helpers'

const WASP_SERVER_URL = 'http://localhost:3001'

// The `Tasks` CRUD of this app only has a default `create`, so there's no test
// for the default `update`.
test.describe('default CRUD operations', () => {
  test.describe.configure({ mode: 'serial' })

  const credentials = generateRandomCredentials()

  test.beforeAll(async ({ browser }) => {
    const page = await browser.newPage()
    await performSignup(page, credentials)
    await expect(page.locator('body')).toContainText(
      `You've signed up successfully! Check your email for the confirmation link.`
    )
    await page.close()
  })

  test("default create rejects fields that aren't the entity's own", async ({
    page,
  }) => {
    const { authorization, userId } = await logInAndGetSession(page, credentials)

    const nestedWrites = {
      user: { connect: { id: userId } },
      votes: { create: [] },
    }
    for (const [field, nestedWrite] of Object.entries(nestedWrites)) {
      const response = await postToCrud(page, authorization, 'create', {
        description: `nested ${field}`,
        userId,
        [field]: nestedWrite,
      })
      expect(response.status()).toBe(400)
      expect(await response.json()).toEqual({
        message: `Only scalar entity fields are supported, got: ${field}`,
      })
    }
  })

  test('default create accepts foreign keys', async ({ page }) => {
    const { authorization, userId } = await logInAndGetSession(page, credentials)

    const response = await postToCrud(page, authorization, 'create', {
      description: 'with a foreign key',
      userId,
    })
    expect(response.status()).toBe(200)
    expect((await response.json()).json).toMatchObject({ userId })
  })

  test('default create ignores inherited fields', async ({ page }) => {
    const { authorization, userId } = await logInAndGetSession(page, credentials)

    const description = 'with an inherited user'
    await postToCrud(page, authorization, 'create', {
      description,
      // A computed key keeps `__proto__` in the request body.
      ['__proto__']: { user: { connect: { id: userId } } },
    })

    const response = await postToCrud(page, authorization, 'get-all', {})
    expect(response.status()).toBe(200)
    const tasks: { description: string }[] = (await response.json()).json
    // The task from the previous test shows that we can read the tasks.
    const descriptions = tasks.map((task) => task.description)
    expect(descriptions).toContain('with a foreign key')
    expect(descriptions).not.toContain(description)
  })
})

async function logInAndGetSession(
  page: Page,
  credentials: { email: string; password: string }
): Promise<{ authorization: string; userId: number }> {
  await performLogin(page, credentials)
  await page.waitForSelector('text=User Auth Fields Demo')

  const getAllTasksRequest = page.waitForRequest(
    (request) =>
      request.method() === 'POST' &&
      request.url() === `${WASP_SERVER_URL}/crud/Tasks/get-all`
  )
  await page.goto('/crud')
  const { authorization } = (await getAllTasksRequest).headers()

  const response = await page.request.get(`${WASP_SERVER_URL}/auth/me`, {
    headers: { authorization },
  })
  return { authorization, userId: (await response.json()).json.id }
}

function postToCrud(
  page: Page,
  authorization: string,
  operation: string,
  args: unknown
) {
  return page.request.post(`${WASP_SERVER_URL}/crud/Tasks/${operation}`, {
    headers: { authorization },
    data: { json: args },
  })
}
