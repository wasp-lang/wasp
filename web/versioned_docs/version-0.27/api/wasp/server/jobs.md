# wasp/server/jobs

Your app's [Jobs](https://wasp.sh/docs/features/jobs), which you can submit
from your server code.

Wasp generates two exports per Job, named after the worker function you
pass to `job` in the Wasp Spec:

- A value with the same name as the worker function (e.g. `mySpecialJob`),
  of type [PgBossJob](#pgbossjob). Use it to submit the Job.
- A generic type named after the worker function in PascalCase (e.g.
  `MySpecialJob<Input, Output>`), which is a [JobFn](#jobfn) with the Job's
  Entities. Use it to type the worker function.

## Placeholder Types

### PgBossJob {#pgbossjob}

:::note[Placeholder]
You can't import this name. Wasp generates the real exports from your Wasp Spec, named as the top of this page explains. This entry documents their general type.
:::

A Job you can submit to be executed by its executor, pg-boss.

In the values Wasp generates (e.g. `mySpecialJob`), `Input` is `JSONObject`
and `Output` is `JSONValue | void`, so `submit` accepts any JSON object, not
only the `Input` type of the worker function.

#### Extends

- [`Job`](#job)

#### Type Parameters

##### Input {#input}

`Input` *extends* [`JSONObject`](#jsonobject)

The type of the data you submit the Job with.

##### Output {#output}

`Output` *extends* [`JSONValue`](#jsonvalue) \| `void`

The type of the Job's result.

##### Entities {#entities}

`Entities`

The Entities the Job uses.

#### Properties

##### executorName {#executorname-1}

> `readonly` **executorName**: `string` \| `symbol`

The name of the Job's executor (a `Symbol` for pg-boss).

###### Overrides

[`Job`](#job).[`executorName`](#executorname)

##### jobName {#jobname-1}

> `readonly` **jobName**: `string`

The Job's name, which Wasp derives from the worker function you pass to
`job` in the Wasp Spec.

###### Overrides

[`Job`](#job).[`jobName`](#jobname)

#### Methods

##### delay() {#delay}

> **delay**(`startAfter`): [`PgBossJob`](#pgbossjob)\<`Input`, `Output`, `Entities`\>

Returns a copy of this Job that delays the invocation of the worker
function when you submit it.

###### Parameters

###### startAfter

`string` \| `number` \| `Date`

When to run the Job. One of:

- A number: the number of seconds to delay.
- A string: a UTC ISO date string (ending in `Z`) to run at.
- A `Date`: the date to run at.

###### Returns

[`PgBossJob`](#pgbossjob)\<`Input`, `Output`, `Entities`\>

###### Example

```ts
import { mySpecialJob } from "wasp/server/jobs";

const submittedJob = await mySpecialJob
  .delay(10)
  .submit({ name: "Johnny" }, { retryLimit: 2 });
```

##### submit() {#submit}

> **submit**(`jobArgs`, `jobOptions?`): `Promise`\<[`PgBossSubmittedJob`](#pgbosssubmittedjob)\<`Input`\>\>

Submits the Job to be executed by pg-boss.

###### Parameters

###### jobArgs

`Input`

The JSON object the worker function receives as its `args`
  argument. Pass `{}` if the worker function takes no arguments. In
  JavaScript, you can also omit it, and the worker function receives
  `null`.

###### jobOptions?

[`PgBossSendOptions`](#pgbosssendoptions)

pg-boss specific options for the submission. They
  override the ones in the Job's `performExecutorOptions.pgBoss` field in
  the Wasp Spec.

###### Returns

`Promise`\<[`PgBossSubmittedJob`](#pgbosssubmittedjob)\<`Input`\>\>

###### Example

```ts
import { mySpecialJob } from "wasp/server/jobs";

const submittedJob = await mySpecialJob.submit({ name: "Johnny" });
```

***

### JobFn {#jobfn}

> **JobFn**\<`Input`, `Output`, `Entities`\> = (`args`, `context`) => `Promise`\<`Output`\>

:::note[Placeholder]
You can't import this name. Wasp generates the real exports from your Wasp Spec, named as the top of this page explains. This entry documents their general type.
:::

The type of a Job's worker function: an `async` function that performs the
Job's work. The value it returns is the Job's result.

Since Wasp executes Jobs on the server, the worker function's import path
must lead to a Node.js file.

The type Wasp generates for each Job (e.g. `MySpecialJob` for
`mySpecialJob`) fills in `Entities`. You must pass it the other two type
arguments, `Input` and `Output`.

#### Type Parameters

##### Input {#input-2}

`Input` *extends* [`JSONObject`](#jsonobject)

The type of the worker function's `args` argument.

##### Output {#output-1}

`Output` *extends* [`JSONValue`](#jsonvalue) \| `void`

The type of the worker function's return value.

##### Entities {#entities-1}

`Entities`

The type of `context.entities`.

#### Parameters

##### args

`Input`

The data you submit the Job with. For scheduled runs, it's the
  `args` in the Job's `schedule` field, or `null` if you didn't set them.

##### context

The context object. Its `entities` field has the Prisma API
  for each Entity in the Job's `entities` field, keyed by the Entity's name
  (e.g. `context.entities.Task` exposes `prisma.task` from
  [Prisma's CRUD API](https://www.prisma.io/docs/orm/v6/prisma-client/queries/crud)).

<div className="api-nested">

###### entities

`Entities`

</div>

#### Returns

`Promise`\<`Output`\>

#### Example

```ts
import { type MySpecialJob } from "wasp/server/jobs";
import { type Task } from "wasp/entities";

type Input = { name: string };
type Output = { tasks: Task[] };

export const mySpecialJob: MySpecialJob<Input, Output> = async (
  { name },
  context,
) => {
  console.log(`Hello ${name}!`);
  const tasks = await context.entities.Task.findMany({});
  return { tasks };
};
```

## Referenced Types

### Job {#job}

This is a definition of a job (think draft or invocable computation), not the running instance itself.
This can be submitted one or more times to be executed by some job executor via the same instance.
Once submitted, you get a SubmittedJob to track it later.

#### Extended by

- [`PgBossJob`](#pgbossjob)

#### Constructors

##### Constructor

> **new Job**(`jobName`, `executorName`): [`Job`](#job)

###### Parameters

###### jobName

`string`

###### executorName

`string` \| `symbol`

###### Returns

[`Job`](#job)

#### Properties

##### executorName {#executorname}

> `readonly` **executorName**: `string` \| `symbol`

##### jobName {#jobname}

> `readonly` **jobName**: `string`

***

### SubmittedJob {#submittedjob}

This is the result of submitting a Job to some executor.
It can be used by callers to track things, or call executor-specific subclass functionality.

#### Constructors

##### Constructor

> **new SubmittedJob**(`job`, `jobId`): [`SubmittedJob`](#submittedjob)

###### Parameters

###### job

[`Job`](#job)

###### jobId

`string`

###### Returns

[`SubmittedJob`](#submittedjob)

#### Properties

##### job {#job-1}

> `readonly` **job**: [`Job`](#job)

##### jobId {#jobid}

> `readonly` **jobId**: `string`

***

### JSONArray {#jsonarray}

#### Extends

- `Array`\<[`JSONValue`](#jsonvalue)\>

#### Indexable

> \[`n`: `number`\]: [`JSONValue`](#jsonvalue)

***

### JSONObject {#jsonobject}

#### Indexable

> \[`key`: `string`\]: [`JSONValue`](#jsonvalue)

***

### PgBossSubmittedJob {#pgbosssubmittedjob}

The result of submitting a Job, which you can use to track it.

#### Extends

- `Omit`\<[`SubmittedJob`](#submittedjob), `"jobId"`\>

#### Type Parameters

##### Input {#input-1}

`Input` *extends* [`JSONObject`](#jsonobject)

#### Properties

##### job {#job-2}

> `readonly` **job**: [`Job`](#job)

The Job you submitted. It has the Job's `jobName` and `executorName`.

###### Overrides

[`SubmittedJob`](#submittedjob).[`job`](#job-1)

##### jobId {#jobid-1}

> `readonly` **jobId**: `string` \| `null`

The ID of the Job in pg-boss, or `null` if pg-boss didn't create the Job
because of a singleton option like `singletonKey`. In that case,
`pgBoss.cancel` and `pgBoss.resume` reject, and `pgBoss.details` resolves
to `null`.

##### pgBoss {#pgboss}

> `readonly` **pgBoss**: `object`

pg-boss specific functions for the submitted Job.

###### cancel

> `readonly` **cancel**: () => `Promise`\<[`PgBossUpdateResult`](#pgbossupdateresult)\>

Attempts to cancel the Job.

###### Returns

`Promise`\<[`PgBossUpdateResult`](#pgbossupdateresult)\>

###### See

[pg-boss's `cancel` docs](https://github.com/timgit/pg-boss/blob/8.4.2/docs/readme.md#cancelid)

###### details

> `readonly` **details**: () => `Promise`\<[`PgBossJobDetails`](#pgbossjobdetails)\<`Input`\> \| `null`\>

Gets pg-boss's details about the Job, or `null` if it doesn't exist.

###### Returns

`Promise`\<[`PgBossJobDetails`](#pgbossjobdetails)\<`Input`\> \| `null`\>

###### resume

> `readonly` **resume**: () => `Promise`\<[`PgBossUpdateResult`](#pgbossupdateresult)\>

Attempts to resume a cancelled Job.

###### Returns

`Promise`\<[`PgBossUpdateResult`](#pgbossupdateresult)\>

###### See

[pg-boss's `resume` docs](https://github.com/timgit/pg-boss/blob/8.4.2/docs/readme.md#resumeid)

***

### JSONValue {#jsonvalue}

> **JSONValue** = [`PrimitiveJSONValue`](#primitivejsonvalue) \| [`JSONArray`](#jsonarray) \| [`JSONObject`](#jsonobject)

***

### PgBossJobDetails {#pgbossjobdetails}

> **PgBossJobDetails**\<`Input`\> = `object`

pg-boss's details about a submitted Job.

This lists the most common fields. See all of them in
[pg-boss's `getJobById` docs](https://github.com/timgit/pg-boss/blob/8.4.2/docs/readme.md#getjobbyidid).

#### Type Parameters

##### Input {#input-3}

`Input` *extends* [`JSONObject`](#jsonobject)

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-completedon"></a> `completedon` | `Date` \| `null` | When the Job completed, if it did. |
| <a id="property-createdon"></a> `createdon` | `Date` | When the Job was created. |
| <a id="property-data"></a> `data` | `Input` | The data the Job was submitted with. |
| <a id="property-id"></a> `id` | `string` | The ID of the Job in pg-boss. |
| <a id="property-name"></a> `name` | `string` | The name of the Job. |
| <a id="property-output"></a> `output` | `object` \| `null` | The Job's result: - When `state` is `"completed"`, the worker function's return value. pg-boss wraps primitives and arrays in an object with a `value` property (e.g. `{ value: 42 }`), and stores `null` if it returned nothing. - When `state` is `"failed"`, the error. A Job that failed and is waiting to be retried also has the error here. - Otherwise, usually `null`. |
| <a id="property-retrycount"></a> `retrycount` | `number` | How many times pg-boss has retried the Job. |
| <a id="property-startedon"></a> `startedon` | `Date` \| `null` | When the Job started, or `null` if it hasn't started yet. |
| <a id="property-state"></a> `state` | `"created"` \| `"retry"` \| `"active"` \| `"completed"` \| `"expired"` \| `"cancelled"` \| `"failed"` | The Job's state. |

***

### PgBossSendOptions {#pgbosssendoptions}

> **PgBossSendOptions** = `object`

pg-boss's options for submitting a Job.

This lists the most common ones. See all of them in
[pg-boss's `send` docs](https://github.com/timgit/pg-boss/blob/8.4.2/docs/readme.md#sendname-data-options).

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-expireinseconds"></a> `expireInSeconds?` | `number` | How many seconds the Job can run before it expires. |
| <a id="property-priority"></a> `priority?` | `number` | Higher numbers have higher priority. |
| <a id="property-retentionseconds"></a> `retentionSeconds?` | `number` | How many seconds to keep the Job in the queue before archiving it. |
| <a id="property-retrybackoff"></a> `retryBackoff?` | `boolean` | Whether to use exponential backoff between retries. |
| <a id="property-retrydelay"></a> `retryDelay?` | `number` | How many seconds to wait between retries. |
| <a id="property-retrylimit"></a> `retryLimit?` | `number` | How many times to retry the Job if it fails. |
| <a id="property-singletonkey"></a> `singletonKey?` | `string` | Only allows one queued or active submission of this Job with this key at a time. If there already is one, pg-boss doesn't create a new one, and the submitted Job's `jobId` is `null`. |
| <a id="property-startafter"></a> `startAfter?` | `number` \| `string` \| `Date` | Delays the Job like [PgBossJob.delay](#delay). (Default `0`) |

***

### PgBossUpdateResult {#pgbossupdateresult}

> **PgBossUpdateResult** = `object`

pg-boss's result of attempting to cancel or resume a Job.

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-jobs"></a> `jobs` | `string`[] | The IDs of the Jobs pg-boss tried to update: only the submitted Job's. |
| <a id="property-requested"></a> `requested` | `number` | How many Jobs pg-boss tried to update: always `1`. |
| <a id="property-updated"></a> `updated` | `number` | How many Jobs pg-boss updated. It's `0` if pg-boss didn't change the Job (e.g. when you try to cancel a Job that already finished). |

***

### PrimitiveJSONValue {#primitivejsonvalue}

> **PrimitiveJSONValue** = `string` \| `number` \| `boolean` \| `undefined` \| `null`
