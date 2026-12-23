import { QueryClient, QueryClientProvider } from "@tanstack/react-query";
import type { Action, Query } from "@wasp/lib-sdk-core";
import { createElement } from "react";
import { renderToString } from "react-dom/server";
import { describe, expect, it } from "vitest";
import {
  type ActionOptions,
  type OptimisticUpdateDefinition,
  useAction,
} from "../src/operations/hooks";
import { makeQueryCacheKey } from "../src/operations/queries";

type Card = { id: number; listId: number };
type MoveCardInput = { cardId: number; fromListId: number; toListId: number };

const actionError = new Error("The action failed");

describe("useAction optimistic updates", () => {
  it("restores the cached data when the action fails", async () => {
    const queryClient = makeQueryClient();
    const cards = [{ id: 1, listId: 1 }];
    const otherCards = [{ id: 2, listId: 2 }];
    queryClient.setQueryData(getCardsKey(1), cards);
    queryClient.setQueryData(getCardsKey(2), otherCards);
    const moveCard = renderUseAction(queryClient, failingMoveCard, {
      optimisticUpdates: moveCardUpdates,
    });

    await expect(
      moveCard({ cardId: 1, fromListId: 1, toListId: 2 }),
    ).rejects.toBe(actionError);

    expect(queryClient.getQueryData(getCardsKey(1))).toEqual(cards);
    expect(queryClient.getQueryData(getCardsKey(2))).toEqual(otherCards);
  });

  it("restores the cached data when several updates target the same query", async () => {
    const queryClient = makeQueryClient();
    const cards = [
      { id: 1, listId: 1 },
      { id: 2, listId: 1 },
    ];
    queryClient.setQueryData(getCardsKey(1), cards);
    const moveCard = renderUseAction(queryClient, failingMoveCard, {
      optimisticUpdates: moveCardUpdates,
    });

    await expect(
      moveCard({ cardId: 1, fromListId: 1, toListId: 1 }),
    ).rejects.toBe(actionError);

    expect(queryClient.getQueryData(getCardsKey(1))).toEqual(cards);
  });
});

const getCards = Object.assign(async () => [], {
  queryCacheKey: ["operations/get-cards"],
}) as unknown as Query<unknown, Card[]>;

function getCardsKey(listId: number) {
  return makeQueryCacheKey(getCards, { listId });
}

const failingMoveCard = Object.assign(async () => {}, {
  internal: () => Promise.reject(actionError),
}) as unknown as Action<MoveCardInput, void>;

const moveCardUpdates: OptimisticUpdateDefinition<MoveCardInput, Card[]>[] = [
  {
    getQuerySpecifier: ({ fromListId }) => [getCards, { listId: fromListId }],
    updateQuery: ({ cardId }, cards = []) =>
      cards.filter(({ id }) => id !== cardId),
  },
  {
    getQuerySpecifier: ({ toListId }) => [getCards, { listId: toListId }],
    updateQuery: ({ cardId, toListId }, cards = []) => [
      ...cards,
      { id: cardId, listId: toListId },
    ],
  },
];

function makeQueryClient(): QueryClient {
  return new QueryClient({
    // React Query logs failed mutations.
    logger: { log: () => {}, warn: () => {}, error: () => {} },
  });
}

function renderUseAction<Input, Output>(
  queryClient: QueryClient,
  action: Action<Input, Output>,
  options: ActionOptions<Input>,
): Action<Input, Output> {
  let decoratedAction!: Action<Input, Output>;
  function TestComponent() {
    decoratedAction = useAction(action, options);
    return null;
  }
  renderToString(
    createElement(
      QueryClientProvider,
      { client: queryClient },
      createElement(TestComponent),
    ),
  );
  return decoratedAction;
}
