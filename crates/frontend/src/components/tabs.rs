use std::fmt::Display;

use leptos::*;
use leptos_router::A;

use crate::query_updater::use_update_url_query;

#[derive(Clone, Copy, Default, PartialEq)]
pub enum TabStyle {
    #[default]
    Bordered,
    Lifted,
}

impl TabStyle {
    fn class(self) -> &'static str {
        match self {
            Self::Bordered => "tabs tabs-bordered w-fit",
            Self::Lifted => "tabs tabs-lifted",
        }
    }
}

pub struct Tab<T> {
    value: T,
    label: View,
    accent: &'static str,
}

impl<T> Tab<T> {
    pub fn new(value: T, label: impl IntoView) -> Self {
        Self {
            value,
            label: label.into_view(),
            accent: "[--tab-border-color:#a651f5]",
        }
    }

    /// Border colour of the active lifted tab, as a Tailwind class.
    pub fn accent(mut self, accent: &'static str) -> Self {
        self.accent = accent;
        self
    }
}

/// Tab bar. With a `param`, the selected tab is also kept in that query param.
#[component]
pub fn Tabs<T>(
    tabs: Vec<Tab<T>>,
    #[prop(into)] selected: Signal<T>,
    #[prop(into)] on_select: Callback<T>,
    #[prop(default = Some("tab"))] param: Option<&'static str>,
    #[prop(optional)] style: TabStyle,
    #[prop(into, optional)] class: String,
) -> impl IntoView
where
    T: Display + Copy + PartialEq + 'static,
{
    let get_updated_query = use_update_url_query();
    view! {
        <div role="tablist" class=format!("{} {class}", style.class())>
            {tabs
                .into_iter()
                .map(|Tab { value, label, accent }| {
                    let class = move || match (style, selected.get() == value) {
                        (TabStyle::Bordered, true) => "tab tab-active".to_string(),
                        (TabStyle::Bordered, false) => "tab".to_string(),
                        (TabStyle::Lifted, true) => {
                            format!("tab tab-active {accent} text-center font-bold")
                        }
                        (TabStyle::Lifted, false) => "tab text-center font-bold".to_string(),
                    };
                    let on_click = move |_| on_select.call(value);
                    match param {
                        Some(param) => {
                            view! {
                                <A
                                    href=get_updated_query(&[(param, Some(value.to_string()))])
                                    attr:role="tab"
                                    class=class
                                    on:click=on_click
                                >
                                    {label}
                                </A>
                            }
                        }
                        None => {
                            view! {
                                <a role="tab" class=class on:click=on_click>
                                    {label}
                                </a>
                            }
                                .into_view()
                        }
                    }
                })
                .collect_view()}
        </div>
    }
}
