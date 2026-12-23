import Link from "@docusaurus/Link";
import { useActiveVersion } from "@docusaurus/plugin-content-docs/client";
import type { ReactNode } from "react";
import "./Pills.css";

export function Pill({
  children,
  linkToPage,
}: {
  children: ReactNode;
  linkToPage: string;
}) {
  // Link within the docs version this page belongs to, not the latest one.
  // Pills only render on docs pages, so there is always an active version.
  const { path: versionPath } = useActiveVersion(undefined)!;
  return (
    <Link to={versionPath + linkToPage} className="pills">
      {children}
    </Link>
  );
}

export function EmailPill() {
  return <Pill linkToPage="/features/auth/email/overview">Email</Pill>;
}

export function UsernameAndPasswordPill() {
  return (
    <Pill linkToPage="/features/auth/username-and-pass/overview">
      Username & Password
    </Pill>
  );
}

export function SlackPill() {
  return <Pill linkToPage="/features/auth/social-auth/slack">Slack</Pill>;
}

export function DiscordPill() {
  return <Pill linkToPage="/features/auth/social-auth/discord">Discord</Pill>;
}

export function GithubPill() {
  return <Pill linkToPage="/features/auth/social-auth/github">Github</Pill>;
}

export function GooglePill() {
  return <Pill linkToPage="/features/auth/social-auth/google">Google</Pill>;
}

export function KeycloakPill() {
  return <Pill linkToPage="/features/auth/social-auth/keycloak">Keycloak</Pill>;
}

export function MicrosoftPill() {
  return (
    <Pill linkToPage="/features/auth/social-auth/microsoft">Microsoft</Pill>
  );
}
