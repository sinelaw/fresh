/// <reference path="../lib/fresh.d.ts" />

/** The servers a language's settings list: one or several. */
export function serverList(
  servers: FreshConfig.LspServerConfig | FreshConfig.LspServerConfig[] | undefined | null,
): FreshConfig.LspServerConfig[] {
  return Array.isArray(servers) ? servers : servers ? [servers] : [];
}

/** A language's servers with `checker` among them, or not: the others as
 * they were, in their order, and the checker last. A checker is known by
 * its command. */
export function withChecker(
  servers: FreshConfig.LspServerConfig[],
  checker: FreshConfig.LspServerConfig,
  on: boolean,
): FreshConfig.LspServerConfig[] {
  const others = servers.filter((s) => s.command !== checker.command);
  return on ? [...others, checker] : others;
}

/** Whether the servers have the checker, and it is enabled. */
export function hasChecker(servers: FreshConfig.LspServerConfig[], command: string): boolean {
  return servers.some((s) => s.command === command && s.enabled !== false);
}
