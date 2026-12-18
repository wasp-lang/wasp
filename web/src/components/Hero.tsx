import Link from "@docusaurus/Link";
import { useState, type MouseEvent } from "react";
import { BookOpen, Check, Copy, Terminal } from "react-feather";

import {
  AnalyticsEventName,
  CopyMethod,
  Placement,
  trackDeclaredCopy,
  trackEventAttributes,
  trackPlacementAttributes,
} from "../lib/analytics";
import CodeHighlight from "./CodeHighlight";
import SectionContainer from "./Layouts/SectionContainer";

const installCmd = "npm i -g @wasp.sh/wasp-cli@latest";

const InstallCommand = () => {
  const [copied, setCopied] = useState(false);

  const handleCopy = (event: MouseEvent<HTMLButtonElement>) => {
    navigator.clipboard.writeText(installCmd);
    trackDeclaredCopy(event.currentTarget, CopyMethod.Button);
    setCopied(true);
    setTimeout(() => setCopied(false), 1500);
  };

  return (
    <button
      type="button"
      onClick={handleCopy}
      {...trackEventAttributes({
        event: AnalyticsEventName.InstallCommandCopy,
      })}
      className="group flex w-full cursor-pointer items-center justify-between gap-3 border-0 bg-[var(--wasp-code-bg)] px-3 py-2 text-left font-mono text-xs text-wasp-g7 transition hover:text-wasp-black hover:brightness-95"
      title="Click to copy"
      aria-label={`Copy install command: ${installCmd}`}
    >
      <span className="min-w-0 truncate">
        <span className="text-wasp-yellow-dark">$</span> {installCmd}
      </span>
      <span className="shrink-0 text-wasp-g5 opacity-0 transition-opacity group-hover:opacity-100">
        {copied ? <Check size={14} /> : <Copy size={14} />}
      </span>
    </button>
  );
};

const ActionButtons = () => (
  <div className="flex items-center gap-2">
    <Link
      to="/docs/quick-start"
      {...trackEventAttributes({ event: AnalyticsEventName.GetStartedClick })}
      className="inline-flex items-center space-x-2 border-2 border-wasp-black bg-wasp-yellow px-3 py-2 text-sm font-semibold leading-4 text-wasp-black transition duration-200 ease-out hover:bg-wasp-yellow-dark hover:text-wasp-black"
    >
      <Terminal size={16} />
      <span>Get Started</span>
    </Link>

    <Link
      to="/docs"
      className="inline-flex items-center space-x-2 border border-wasp-g3 px-3 py-2 text-sm leading-4 text-wasp-g6 transition duration-200 ease-out hover:border-wasp-g5 hover:text-wasp-g7"
    >
      <BookOpen size={16} />
      <span>Documentation</span>
    </Link>
  </div>
);

const codeTabs = [
  {
    name: "main.wasp.ts",
    language: "typescript",
    source: `import { app, page, query, route } from "@wasp.sh/spec";
import { MainPage } from "./src/MainPage" with { type: "ref" };
import { getTasks } from "./src/tasks" with { type: "ref" };

export default app({
  wasp: { version: "^0.24.0" },
  title: "ToDo App",
  auth: {  // Full-stack auth out-of-the-box.
    userEntity: "User",
    methods: { google: {}, gitHub: {}, email: {} },
    onAuthFailedRedirectTo: "/login"
  },
  spec: [
    route("RootRoute", "/", page(MainPage, {
      authRequired: true
    })),
    query(getTasks, {
      entities: ["Task"]  // Automatic cache invalidation.
    })
  ]
});`,
  },
  {
    name: "MainPage.tsx",
    language: "tsx",
    source: `import { getTasks, useQuery } from "wasp/client/operations";

export function MainPage() {
  const { data: tasks } = useQuery(getTasks);

  return (
    <div>
      <h1>Tasks</h1>
      {tasks?.map(task => (
        <div key={task.id}>{task.description}</div>
      ))}
    </div>
  );
}`,
  },
  {
    name: "tasks.ts",
    language: "typescript",
    source: `import { type GetTasks } from "wasp/server/operations";
import { HttpError } from "wasp/server";
import { Task } from "wasp/entities";

export const getTasks: GetTasks<void, Task[]> = async (
  _args,
  context
) => {
  if (!context.user) throw new HttpError(401);

  return context.entities.Task.findMany({
    where: { user: { id: context.user.id } },
    orderBy: { id: "desc" },
  });
};`,
  },
  {
    name: "schema.prisma",
    language: "prisma",
    source: `model User {
  id    Int     @id @default(autoincrement())
  email String  @unique
  tasks Task[]
}

model Task {
  id          Int     @id @default(autoincrement())
  description String
  isDone      Boolean @default(false)
  user        User    @relation(fields: [userId], references: [id])
  userId      Int
}`,
  },
];

function TabbedCodeViewer() {
  const [activeTab, setActiveTab] = useState(0);

  return (
    <div className="flex h-full w-full flex-col border border-wasp-g3">
      {/* Tab bar */}
      <div className="tab-bar-fade-mobile flex overflow-x-auto border-b border-wasp-g3">
        {codeTabs.map((t, i) => (
          <button
            key={t.name}
            onClick={() => setActiveTab(i)}
            className={`shrink-0 px-4 py-2 font-mono text-xs transition-colors ${
              i === activeTab
                ? "font-semibold text-wasp-black"
                : "text-wasp-g5 hover:text-wasp-g7"
            }`}
          >
            {i === activeTab ? (
              <>
                [<span className="bg-wasp-yellow-light">{t.name}</span>]
              </>
            ) : (
              t.name
            )}
          </button>
        ))}
      </div>
      {/* Code block — all tabs rendered, inactive ones invisible, CSS grid
          stacking ensures the container always matches the tallest tab. */}
      <div className="grid min-w-0 flex-1">
        {codeTabs.map((t, i) => (
          <div
            key={t.name}
            className={`col-start-1 row-start-1 min-w-0 text-xs sm:text-sm ${
              i !== activeTab ? "invisible" : ""
            }`}
          >
            <CodeHighlight language={t.language} source={t.source} />
          </div>
        ))}
      </div>
    </div>
  );
}

const Hero = () => {
  return (
    <SectionContainer className="xl:pt-24">
      <div
        className="xl:grid xl:grid-cols-12 xl:gap-16"
        {...trackPlacementAttributes(Placement.Hero)}
      >
        <div className="z-10 flex flex-col justify-between gap-12 xl:col-span-6 xl:min-w-0">
          {/* Hero title and subtitle */}
          <div>
            <h1
              className={`text-4xl font-extrabold uppercase leading-[1.2] tracking-[-2px] text-wasp-black lg:text-[52px]`}
            >
              Move{" "}
              <span className="inline-block bg-wasp-yellow px-2 leading-[1.1]">
                fast
              </span>{" "}
              and{" "}
              <span className="inline-block bg-wasp-yellow px-2 leading-[1.1]">
                understand
              </span>{" "}
              things.
            </h1>

            <p className="mt-6 max-w-[500px] text-base leading-[1.75] text-wasp-g6">
              Wasp is a batteries-included web framework with a{" "}
              <span className="font-bold">
                Spec - describe your full-stack web app in TypeScript
              </span>
              , instead of assembling it piece by piece.
              <span className="mt-3 block">
                Auth, RPC, APIs, jobs, email, WebSockets, and more.
              </span>
              <span className="mt-3 block font-bold">
                React &amp; Node.js. Deploy anywhere.
              </span>
            </p>
          </div>{" "}
          {/* EOF Hero title and subtitle */}
          {/* w-fit so the install bar below matches the buttons' combined width. */}
          <div className="w-fit">
            <ActionButtons />
            <div className="mt-4">
              <InstallCommand />
            </div>
          </div>
        </div>
        <div className="mt-16 flex w-full xl:col-span-6 xl:mt-0 xl:min-w-0">
          <TabbedCodeViewer />
        </div>
      </div>

      {/* 1-min video */}
      {/*
      <div className='flex justify-center mt-20'>
        <div className='w-full lg:w-2/3 xl:w-3/5'>
          <div
            className="relative w-full rounded-md shadow-lg"
            style={{ padding: '56.25% 0 0 0' }}
          >
            <iframe
              title="Demo video showcasing Wasp"
              className="absolute h-full w-full rounded-md"
              src="https://www.youtube-nocookie.com/embed/YaaTJOhx68I?playlist=YaaTJOhx68I&autoplay=0&loop=1&controls=0&showinfo=1&modestbranding=0&rel=0&disablekb=0&mute=1"
              style={{ top: 0, left: 0 }}
              frameBorder="0"
              allow="autoplay; modestbranding; encrypted-media"
            />
          </div>
        </div>
      </div>
      */}

      {/* PH & YC badges */}
      {/*
      <div className='flex justify-center items-center space-x-4 mt-20 mb-10 md:mt-28 md:mb-0'>
        <PHBadge />
        <div
          className={`
            h-11 border border-transparent border-l-neutral-400/50
          `}
        />
        <img
          className='w-32 md:w-[180px]'
          src='img/site/logos/yc-logo.webp'
          alt='YC'
        />
      </div>
      */}
    </SectionContainer>
  );
};

export default Hero;
