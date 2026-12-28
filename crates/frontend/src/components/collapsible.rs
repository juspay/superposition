use leptos::*;

/// A bordered row that expands to show its children. The header shows `title`, then `aside` and
/// `actions` at the end. Clicks inside `actions` don't toggle it.
#[component]
pub fn Collapsible(
    title: View,
    #[prop(optional)] aside: Option<View>,
    #[prop(optional)] actions: Option<View>,
    children: Children,
) -> impl IntoView {
    view! {
        <details class="collapse collapse-arrow border border-base-200">
            <summary class="collapse-title pr-12">
                <div class="flex items-center gap-4">
                    <div class="flex grow items-center gap-2">{title}</div>
                    {aside}
                    {actions
                        .map(|actions| {
                            view! {
                                <div
                                    class="flex items-center"
                                    on:click=|ev| {
                                        ev.prevent_default();
                                        ev.stop_propagation();
                                    }
                                >
                                    {actions}
                                </div>
                            }
                        })}
                </div>
            </summary>
            <div class="collapse-content">{children()}</div>
        </details>
    }
}
