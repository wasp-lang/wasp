import { Prisma } from "@prisma/client";
import { mockServer } from "@wasp/test-utils";
import { expect, test } from "vitest";
import { getSerializedObjects } from "wasp/client/operations";
import { SERIALIZABLE_OBJECTS_FIXTURE } from "../../rpcTests/operations/fixtures";

const { mockQuery } = mockServer();

// `mockQuery` serializes the data with its own import of `superjson`. This
// checks that it's the instance Wasp registers its custom types on, like
// Prisma's `Decimal`.
test("a mocked query returns the types that Wasp serializes", async () => {
  mockQuery(getSerializedObjects, SERIALIZABLE_OBJECTS_FIXTURE);

  const serializedObjects = await getSerializedObjects();

  expect(serializedObjects.decimal).toBeInstanceOf(Prisma.Decimal);
  expect(
    serializedObjects.decimal.equals(SERIALIZABLE_OBJECTS_FIXTURE.decimal),
  ).toBe(true);
  expect(serializedObjects.date).toEqual(SERIALIZABLE_OBJECTS_FIXTURE.date);
  expect(serializedObjects.bigint).toBe(SERIALIZABLE_OBJECTS_FIXTURE.bigint);
});
