use crate::utils::path::path_as_bytes;
use gtk::{glib, prelude::*};
use std::path::{Path, PathBuf};

pub fn file_row(
    filename: PathBuf,
    on_remove: impl Fn(&gtk::ListBoxRow, &Path) + 'static,
) -> Option<gtk::ListBoxRow> {
    let basename = filename.file_name()?;

    let grid = gtk::Grid::builder()
        .margin_start(10)
        .margin_end(10)
        .margin_top(10)
        .margin_bottom(10)
        .build();

    let label1 = gtk::Label::builder()
        .label(basename.to_string_lossy().as_ref())
        .margin_bottom(5)
        .halign(gtk::Align::Start)
        .hexpand(true)
        .build();
    label1.add_css_class("bold");
    grid.attach(&label1, 0, 0, 1, 1);

    let remove_button = gtk::Button::builder()
        .icon_name("window-close")
        .tooltip_text("Forget this file.")
        .has_frame(false)
        .vexpand(false)
        .hexpand(false)
        .build();
    grid.attach(&remove_button, 1, 0, 1, 1);

    let label2 = gtk::Label::builder()
        .label(filename.to_string_lossy().as_ref())
        .halign(gtk::Align::Start)
        .build();
    if !filename.is_file() {
        label2.set_tooltip_text(Some("File does not exist."));
        label2.add_css_class("error");
    }
    grid.attach(&label2, 0, 1, 2, 1);

    let row = gtk::ListBoxRow::builder()
        .action_name("app.open-file")
        .action_target(&path_as_bytes(&filename).to_variant())
        .css_classes(["frame"])
        .child(&grid)
        .build();

    remove_button.connect_clicked(glib::clone!(
        #[weak]
        row,
        move |_| {
            on_remove(&row, &filename);
        }
    ));

    set_group_title(&row, "Recent files");

    Some(row)
}

pub fn set_group_title(row: &gtk::ListBoxRow, title: &str) {
    unsafe {
        row.set_data("group_title", title.to_string());
    }
}

pub fn get_group_title(row: &gtk::ListBoxRow) -> Option<String> {
    unsafe {
        row.data::<String>("group_title")
            .map(|h| h.as_ref().clone())
    }
}
