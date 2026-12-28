use std::{collections::HashSet, fmt::Display, hash::Hash};

use leptos::*;
use leptos_router::A;
use strum::IntoEnumIterator;

use crate::components::form::label::Label;

use super::dropdown::utils::DropdownOption;

#[component]
pub fn Badge<T>(
    #[prop(into)] options: Signal<Vec<T>>,
    #[prop(into, optional)] handle_remove: Option<Callback<T, ()>>,
    #[prop(into, default = String::new())] class: String,
    #[prop(into, optional)] href_fn: Option<Callback<T, String>>,
) -> impl IntoView
where
    T: DropdownOption + Clone + 'static,
{
    view! {
        <Show when=move || { !options.get().is_empty() }>
            <div class=format!("flex flex-wrap gap-2 break-words w-[inherit] {}", class)>
                <For
                    each=move || { options.get() }
                    key=move |option| { option.key() }
                    children=move |option| {
                        let label = option.label();
                        view! {
                            <div class="flex justify-between badge badge-primary badge-outline">
                                {if let Some(href_fn) = href_fn {
                                    view! { <A href=href_fn.call(option.clone())>{label}</A> }
                                        .into_view()
                                } else {
                                    view! { {label} }.into_view()
                                }}
                                {if let Some(on_remove) = handle_remove {
                                    view! {
                                        <button
                                            class="btn btn-xs btn-circle btn-ghost"
                                            on:click=move |_| on_remove.call(option.clone())
                                        >
                                            <i class="ri-close-line"></i>
                                        </button>
                                    }
                                        .into_view()
                                } else {
                                    ().into_view()
                                }}
                            </div>
                        }
                    }
                />
            </div>
        </Show>
    }
}

#[derive(Clone, Copy, Default)]
pub enum PillColor {
    #[default]
    Gray,
    Muted,
    Amber,
    Blue,
    Sky,
    Violet,
}

impl PillColor {
    fn class(self) -> &'static str {
        match self {
            Self::Gray => "bg-gray-200",
            Self::Muted => "bg-gray-100 text-gray-500",
            Self::Amber => "bg-amber-50 text-amber-700",
            Self::Blue => "bg-blue-50 text-blue-700",
            Self::Sky => "bg-sky-100 text-sky-800",
            Self::Violet => "bg-violet-100 text-violet-800",
        }
    }
}

#[component]
pub fn Pill<T: Display + Clone + 'static>(
    #[prop(into)] data: T,
    #[prop(optional_no_strip)] renderer: Option<Callback<T, View>>,
    #[prop(into, default = String::new())] icon_class: String,
    #[prop(default = true)] deletable: bool,
    #[prop(into, default = Callback::new(move |_: T| () ))] on_delete: Callback<T>,
    #[prop(optional)] color: PillColor,
    #[prop(into, optional)] title: String,
) -> impl IntoView {
    let data_st = StoredValue::new(data);

    view! {
        <div
            class=format!("badge badge-sm !h-fit py-[1px] flex gap-1 {}", color.class())
            title=title
        >
            {if !icon_class.is_empty() {
                view! { <i class=icon_class.clone() /> }.into_view()
            } else {
                ().into_view()
            }}
            {match renderer {
                Some(renderer) => renderer.call(data_st.get_value()),
                None => view! { <span>{data_st.get_value().to_string()}</span> }.into_view(),
            }}
            <Show when=move || { deletable }>
                <i
                    class="ri-close-line cursor-pointer"
                    on:click=move |ev| {
                        ev.prevent_default();
                        on_delete.call(data_st.get_value())
                    }
                />
            </Show>
        </div>
    }
}

#[component]
pub fn ListPills<T>(
    #[prop(into)] label: String,
    #[prop(into)] items: Vec<T>,
    #[prop(optional)] pill_renderer: Option<Callback<T, View>>,
    #[prop(into)] on_delete: Callback<usize>,
) -> impl IntoView
where
    T: Display + Clone + 'static,
{
    if items.is_empty() {
        return ().into_view();
    }

    view! {
        <div class="flex gap-2 items-center">
            <div class="min-w-fit flex items-center gap-[2px] text-xs">
                {label} <span class="text-[10px] text-slate-400">"(any of)"</span>
            </div>
            <div class="flex gap-[2px] items-center flex-wrap">
                {items
                    .into_iter()
                    .enumerate()
                    .map(|(idx, item)| {
                        view! {
                            <Pill
                                data=item
                                renderer=pill_renderer
                                on_delete=move |_| on_delete.call(idx)
                            />
                        }
                    })
                    .collect_view()}
            </div>
        </div>
    }
    .into_view()
}

#[component]
pub fn GlassyPills<T: IntoEnumIterator + Display + Eq + Hash + Copy + 'static>(
    #[prop(into)] selected: Signal<Vec<T>>,
    #[prop(into)] title: String,
    #[prop(into)] on_click: Callback<Vec<T>, ()>,
) -> impl IntoView {
    let get_updated_items = move |checked: bool, item: T| {
        let mut old_group_vector: HashSet<T> = HashSet::from_iter(selected.get());

        if checked {
            old_group_vector.insert(item);
        } else {
            old_group_vector.remove(&item);
        }
        Vec::from_iter(old_group_vector)
    };

    view! {
        <div class="form-control w-full">
            <Label title />
            <div class="flex flex-row flex-wrap justify-start gap-5">
                {T::iter()
                    .map(|item| {
                        let label = item.to_string();
                        let input_id = format!("{label}-checkbox");

                        view! {
                            <div>
                                <input
                                    type="checkbox"
                                    id=&input_id
                                    class="peer hidden"
                                    checked=selected.get().contains(&item)
                                    on:change=move |event| {
                                        let checked = event_target_checked(&event);
                                        on_click.call(get_updated_items(checked, item));
                                    }
                                />
                                <label
                                    for=&input_id
                                    class="badge h-[30px] px-6 py-2 peer-checked:bg-purple-500 peer-checked:border-purple-500 peer-checked:text-white cursor-pointer transition duration-300 ease-in-out peer-checked:shadow-purple-500 peer-checked:shadow-md shadow-inner shadow-slate-500"
                                >
                                    {label}
                                </label>
                            </div>
                        }
                    })
                    .collect_view()}
            </div>
        </div>
    }
}
