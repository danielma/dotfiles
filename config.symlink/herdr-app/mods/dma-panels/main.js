import { View, div } from "gpui-kit";
import { h_flex } from "gpui-base";
import { layout, run, theme } from "herdr";

export default class CustomPanels extends View {
  render() {
    const t = theme();
    const root = layout();
    const panel = root?.children?.[1]?.children?.find(node => node.id === "work-body")
      ?.children?.find(node => node.id === "sheet")?.children?.find(node => node.id === "panel");
    const body = panel?.children?.find(node => node.id === "panel-body");
    const button = (id, label) => {
      const active = !panel?.hidden && body?.active === id;
      return div().id(`custom-panel-${id}`).h(24).px(9).flex_none().flex().items_center().rounded(6)
        .text_size(12).bg(active ? t.selected : t.chrome).text_color(active ? t.foreground : t.muted)
        .hover(s => s.bg(t.hover)).on_click(() => {
          if (active) run("layout.hide", { id: "panel" });
          else {
            run("layout.select", { stack: "panel-body", child: id });
            run("layout.show", { id: "panel" });
          }
        }).child(label);
    };

    return h_flex().h_full().px(10).gap(6).items_center().bg(t.chrome)
      .border_b(1).border_color(t.border)
      .child(button("linear", "Linear"))
      .child(button("todo", "Todo"));
  }
}
