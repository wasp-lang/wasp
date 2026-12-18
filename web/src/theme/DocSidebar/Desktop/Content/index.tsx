import { ThemeClassNames } from "@docusaurus/theme-common";
import {
  useAnnouncementBar,
  useScrollPosition,
} from "@docusaurus/theme-common/internal";
import { translate } from "@docusaurus/Translate";
import { Placement, trackPlacementAttributes } from "@site/src/lib/analytics";
import type { Props } from "@theme/DocSidebar/Desktop/Content";
import DocSidebarItems from "@theme/DocSidebarItems";
import clsx from "clsx";
import { useEffect, useRef, useState, type ReactNode } from "react";
import styles from "./styles.module.css";

const ACTIVE_LINK_SELECTOR = 'a[aria-current="page"]';
const SCROLL_PADDING_PX = 8;

export default function DocSidebarDesktopContent({
  path,
  sidebar,
  className,
}: Props): ReactNode {
  const { isActive: isAnnouncementBarActive } = useAnnouncementBar();
  const isScrolledToTop = useIsScrolledToTop();
  const containerRef = useRef<HTMLElement>(null);

  useEffect(() => {
    const container = containerRef.current;

    if (!container) {
      return;
    }

    const animationFrameId = window.requestAnimationFrame(() => {
      scrollActiveLinkIntoView(container);
    });

    return () => {
      window.cancelAnimationFrame(animationFrameId);
    };
  }, [path]);

  return (
    <nav
      ref={containerRef}
      {...trackPlacementAttributes(Placement.Sidebar)}
      aria-label={translate({
        id: "theme.docs.sidebar.navAriaLabel",
        message: "Docs sidebar",
        description: "The ARIA label for the sidebar navigation",
      })}
      className={clsx(
        "menu thin-scrollbar",
        styles.menu,
        // At the top of the page, the bars above the navbar push the sticky
        // sidebar down, so the menu leaves room for them at its bottom.
        isScrolledToTop && styles.menuAtTop,
        isScrolledToTop &&
          isAnnouncementBarActive &&
          styles.menuWithAnnouncementBar,
        className,
      )}
    >
      <ul className={clsx(ThemeClassNames.docs.docSidebarMenu, "menu__list")}>
        <DocSidebarItems items={sidebar} activePath={path} level={1} />
      </ul>
    </nav>
  );
}

function useIsScrolledToTop() {
  const [isScrolledToTop, setIsScrolledToTop] = useState(true);

  useScrollPosition(({ scrollY }) => {
    setIsScrolledToTop(scrollY === 0);
  }, []);

  return isScrolledToTop;
}

function scrollActiveLinkIntoView(container: HTMLElement): void {
  const activeLink = container.querySelector<HTMLElement>(ACTIVE_LINK_SELECTOR);

  if (!activeLink) {
    return;
  }

  const containerRect = container.getBoundingClientRect();
  const activeLinkRect = activeLink.getBoundingClientRect();

  if (activeLinkRect.top < containerRect.top) {
    container.scrollTop +=
      activeLinkRect.top - containerRect.top - SCROLL_PADDING_PX;
  } else if (activeLinkRect.bottom > containerRect.bottom) {
    container.scrollTop +=
      activeLinkRect.bottom - containerRect.bottom + SCROLL_PADDING_PX;
  }
}
