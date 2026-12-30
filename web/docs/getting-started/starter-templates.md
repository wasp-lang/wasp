---
title: "Starter templates for Wasp: basic, minimal and SaaS"
sidebar_label: Starter templates
description: "Create a new Wasp project from a template with `wasp new`: basic, minimal, or the OpenSaaS.sh template with auth, Stripe payments, Tailwind, and cron jobs."
---

import Trackable from '@site/src/components/Trackable';
import { ImgWithCaption } from '@site/blog/components/ImgWithCaption';

# Starter templates

We created a few starter templates to help you get started with Wasp. Check out the [list below](#available-templates).

## Using a Template

Run <InlineWaspCommand command="wasp new" /> to run the interactive mode for creating a new Wasp project.

It will ask you for the project name, and then for the template to use:

```
$ wasp new
Enter the project name (e.g. my-project) ▸ MyFirstProject
Choose a starter template
[1] basic (default)
    A basic starter template designed to help you get up and running quickly.
    It features examples covering the most common use cases.
[2] minimal
    A minimal starter template that features just a single page.
[3] saas
    Everything a SaaS needs! Comes with Auth, ChatGPT API, Tailwind, Stripe payments and more.
    Check out https://opensaas.sh/ for more details.
 ▸ 1

🐝 --- Creating your project from the "basic" template... -------------------------

✅ --- Created a new Wasp app in `./MyFirstProject`. ------------------------------

To run your new app, do:
    cd MyFirstProject
    wasp dev

Check the README.md for additional guidance!
```

## Available Templates

When you have a good idea for a new product, you don't want to waste your time on setting up common things like authentication, database, etc. That's why we created a few starter templates to help you get started with Wasp.

### OpenSaaS.sh template

<ImgWithCaption alt="SaaS Template" source="/img/docs/getting-started/starter-templates/open-saas-banner.png" width="720px" justifyContent="flex-start" />

Everything a SaaS needs! Comes with Auth, ChatGPT API, Tailwind, Stripe payments, and more. Check out https://opensaas.sh/ for more details.

**Features:** Stripe Payments, OpenAI GPT API, Google Auth, SendGrid, Tailwind, & Cron Jobs

Use this template:

<Trackable event="CLI Command: Copy" command="wasp_new">

```shell auto-cli
wasp new <project-name> -t saas
```

</Trackable>

### Basic Template

<ImgWithCaption alt="Basic Template" source="/img/docs/getting-started/starter-templates/basic-welcome-page.png" width="720px" justifyContent="flex-start" />

The default template: a to-do app with email and password auth, tasks and tags, styled with Tailwind. It covers the features most apps need, like pages, auth, entities, queries, and actions.

When you run it for the first time, it opens on a welcome page that walks you through the app: creating a user and logging in, managing tasks, inspecting your app and data with <InlineWaspCommand command="wasp studio" /> and <InlineWaspCommand command="wasp db studio" />, finding the docs for each Wasp feature, and deploying.

Use this template:

```shell auto-cli
wasp new <project-name> -t basic
```

### Minimal Template

<ImgWithCaption alt="Minimal Template" source="/img/docs/getting-started/starter-templates/minimal-main-page.png" width="720px" justifyContent="flex-start" />

A minimal starter template that features just a single page. Perfect for starting from scratch with the bare essentials.

Use this template:

<Trackable event="CLI Command: Copy" command="wasp_new">

```shell auto-cli
wasp new <project-name> -t minimal
```

</Trackable>
