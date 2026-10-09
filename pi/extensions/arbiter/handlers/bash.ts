import type { ExtensionContext } from "@earendil-works/pi-coding-agent";
import { DynamicBorder } from "@earendil-works/pi-coding-agent";
import { Container, Text, matchesKey } from "@earendil-works/pi-tui";

import { ToolHandler, type ToolCall } from "../handler.js";

const CHOICES = ["Accept", "Reject"] as const;

/**
 * Handler for the `bash` tool.
 *
 * Presents the command in a styled verification UI.
 */
export class BashHandler extends ToolHandler {
  async verify(toolCall: ToolCall, ctx: ExtensionContext): Promise<boolean> {
    const command = (toolCall.input.command as string | undefined) ?? "";

    return ctx.ui.custom<boolean>((tui, theme, _kb, done) => {
      let selected = 0;

      const accent = (s: string) => theme.fg("accent", s);
      const topBorder = new DynamicBorder(accent);
      const bottomBorder = new DynamicBorder(accent);

      const header = new Container();
      header.addChild(new Text(theme.fg("text", " Verify: bash"), 0, 0));
      header.addChild(new Text("", 0, 0));
      for (const line of command.split("\n")) {
        header.addChild(new Text(` ${theme.fg("text", line)}`, 0, 0));
      }
      header.addChild(new Text("", 0, 0));

      const hint = new Text(
        theme.fg("dim", " \u2191\u2193 select \u00b7 enter confirm \u00b7 esc cancel"),
        0,
        0,
      );

      const renderChoices = (width: number): string[] => {
        const lines: string[] = [];
        CHOICES.forEach((label, i) => {
          const marker = i === selected ? "\u203a " : "  ";
          const text = `${marker}${label}`;
          lines.push(
            ...new Text(i === selected ? accent(text) : theme.fg("muted", text), 0, 0).render(width),
          );
        });
        return lines;
      };

      return {
        render(width: number): string[] {
          return [
            ...topBorder.render(width),
            ...header.render(width),
            ...renderChoices(width),
            ...new Text("", 0, 0).render(width),
            ...hint.render(width),
            ...bottomBorder.render(width),
          ];
        },

        handleInput(data: string) {
          if (matchesKey(data, "up")) {
            selected = (selected + CHOICES.length - 1) % CHOICES.length;
          } else if (matchesKey(data, "down")) {
            selected = (selected + 1) % CHOICES.length;
          } else if (matchesKey(data, "enter")) {
            done(selected === 0);
            return;
          } else if (matchesKey(data, "escape")) {
            done(false);
            return;
          }
          tui.requestRender();
        },

        invalidate() {},
      };
    });
  }
}
