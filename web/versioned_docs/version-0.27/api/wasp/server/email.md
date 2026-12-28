# wasp/server/email

[Send emails](https://wasp.sh/docs/features/email) from your server code.

Only available if your app sets the `emailSender` field of the app spec.

## Type Aliases

### Email {#email}

> **Email** = `object`

An email to send with [`emailSender.send`](#send).

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-from"></a> `from?` | [`EmailFromField`](#emailfromfield) | The sender's details. It's optional if you set up the `defaultFrom` field of `emailSender` in the app spec, and required otherwise. |
| <a id="property-html"></a> `html` | `string` | The HTML version of the email. |
| <a id="property-subject"></a> `subject` | `string` | The subject of the email. |
| <a id="property-text"></a> `text` | `string` | The text version of the email. |
| <a id="property-to"></a> `to` | `string` | The recipient's email address. |

***

### EmailFromField {#emailfromfield}

> **EmailFromField** = `object`

The sender of an [Email](#email).

It has the sender's `email` address, and optionally their `name`.

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-email"></a> `email` | `string` |
| <a id="property-name"></a> `name?` | `string` |

***

### EmailSender {#emailsender}

> **EmailSender** = `object`

The type of [emailSender](#emailsender-1).

#### Methods

##### send() {#send}

> **send**(`email`): `Promise`\<`any`\>

Sends an email.

###### Parameters

###### email

[`Email`](#email)

###### Returns

`Promise`\<`any`\>

The [SentMessageInfo](#sentmessageinfo) of the sent email.

***

### SentMessageInfo {#sentmessageinfo}

> **SentMessageInfo** = `any`

The status of a sent email, returned by
[`emailSender.send`](#send). It varies depending on the
provider you use.

## Variables

### emailSender {#emailsender-1}

> `const` **emailSender**: [`EmailSender`](#emailsender)

Sends emails with the provider you set up in the `emailSender` field of the
app spec.

#### Example

```ts
import { emailSender } from "wasp/server/email";

// In some action handler...
const info = await emailSender.send({
  from: {
    name: "John Doe",
    email: "john@doe.com",
  },
  to: "user@domain.com",
  subject: "Saying hello",
  text: "Hello world",
  html: "Hello <strong>world</strong>",
});
```

#### See

[Providers](https://wasp.sh/docs/features/email#providers)
