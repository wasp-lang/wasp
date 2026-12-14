import { GetQueryResolved, GetAllQueryResolved } from 'wasp/server/crud/tasks';
export declare const tasks: {
    get: {
        query: import("../operations/queries/core.js").QueryFor<GetQueryResolved>;
        useQuery: (queryFnArgs?: import(".prisma/client").Prisma.TaskWhereUniqueInput | undefined, options?: any) => import("@tanstack/react-query").UseQueryResult<{
            id: number;
            description: string;
            isDone: boolean;
        } | null, Error>;
    };
    getAll: {
        query: import("../operations/queries/core.js").QueryFor<GetAllQueryResolved>;
        useQuery: (queryFnArgs?: {} | undefined, options?: any) => import("@tanstack/react-query").UseQueryResult<{
            id: number;
            description: string;
            isDone: boolean;
        }[], Error>;
    };
    create: {
        action: (args: {
            id?: number | undefined;
            description: string;
            isDone?: boolean | undefined;
        }) => Promise<{
            id: number;
            description: string;
            isDone: boolean;
        }>;
        useAction: (actionOptions?: {
            optimisticUpdates: import("../operations/hooks.js").OptimisticUpdateDefinition<{
                id?: number | undefined;
                description: string;
                isDone?: boolean | undefined;
            }, any>[];
        } | undefined) => (args: {
            id?: number | undefined;
            description: string;
            isDone?: boolean | undefined;
        }) => Promise<{
            id: number;
            description: string;
            isDone: boolean;
        }>;
    };
};
