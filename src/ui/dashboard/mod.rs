pub mod file_row;
pub mod model;

use crate::primary_accel;
use crate::ui::dashboard::file_row::{file_row, get_group_title};
use crate::ui::dashboard::model::DashboardItem2;
use crate::utils::ui::centered;
use crate::{cache::Cache, ui::dashboard::file_row::set_group_title};
use awesome_gtk::widget::AwesomeWidgetTraverseExt;
use gtk::{gio, glib, prelude::*};

#[derive(Clone)]
pub struct PSDashboard {
    container: gtk::Widget,
    listbox: gtk::ListBox,
}

fn accel_label(accel: &str) -> Option<glib::GString> {
    let (key, mode) = gtk::accelerator_parse(accel)?;
    Some(gtk::accelerator_get_label(key, mode))
}

pub fn action_row(action: &str, label: &str, icon: &str, accel: Option<&str>) -> gtk::ListBoxRow {
    let grid = gtk::Grid::builder()
        .margin_start(10)
        .margin_end(10)
        .margin_top(10)
        .margin_bottom(10)
        .column_spacing(10)
        .build();

    let image = gtk::Image::from_icon_name(icon);
    grid.attach(&image, 0, 0, 1, 2);

    let label1 = gtk::Label::builder()
        .use_markup(true)
        .label(label)
        .margin_bottom(5)
        .halign(gtk::Align::Start)
        .hexpand(true)
        .build();
    grid.attach(&label1, 1, 0, 1, 1);

    if let Some(accel) = accel.and_then(accel_label) {
        let accel_label = gtk::Label::builder()
            .label(accel)
            .halign(gtk::Align::Start)
            .build();
        grid.attach(&accel_label, 1, 1, 2, 1);
    }

    let row = gtk::ListBoxRow::builder()
        .action_name(action)
        .css_classes(["frame"])
        .child(&grid)
        .build();

    set_group_title(&row, "Start");

    row
}

fn header(label: &str) -> gtk::Widget {
    let label = gtk::Label::builder()
        .use_markup(false)
        .label(label)
        .margin_start(10)
        .margin_end(10)
        .margin_top(20)
        .margin_bottom(5)
        .halign(gtk::Align::Start)
        .build();

    let grid = gtk::Grid::builder().css_classes(["background"]).build();
    grid.attach(&label, 0, 0, 1, 1);

    grid.upcast()
}

impl Default for PSDashboard {
    fn default() -> Self {
        let listbox = gtk::ListBox::builder()
            .width_request(400)
            .hexpand(true)
            .build();

        listbox.set_header_func(|row, row_before| {
            let group_before = row_before.and_then(get_group_title);
            let group = get_group_title(row).filter(|group| Some(group) != group_before.as_ref());
            if let Some(header_text) = group {
                row.set_header(Some(&header(&header_text)));
            } else {
                row.set_header(None::<&gtk::Widget>);
            }
        });

        Self {
            container: centered(&listbox),
            listbox,
        }
    }
}

fn create_widget_func(item: &glib::Object) -> gtk::Widget {
    let Some(item) = item
        .downcast_ref::<glib::BoxedAnyObject>()
        .map(|b| b.borrow::<DashboardItem2>())
    else {
        panic!("Bad model item type");
    };

    match *item {
        DashboardItem2::ActionNew => action_row(
            "app.new",
            "New file",
            "document-new",
            Some(primary_accel!("n")),
        )
        .upcast(),
        DashboardItem2::ActionOpen => action_row(
            "app.open",
            "Open...",
            "document-open",
            Some(primary_accel!("o")),
        )
        .upcast(),
        DashboardItem2::RecentFile(ref filename) => {
            if let Some(row) = file_row(
                filename.clone(),
                glib::clone!(
                    // #[weak(rename_to = listbox)]
                    // self.listbox,
                    // #[strong]
                    // cache,
                    move |row, filename| {
                        // cache.remove_file(filename);
                        // listbox.remove(row);
                    }
                ),
            ) {
                row.upcast()
            } else {
                panic!();
            }
        }
    }
}

impl PSDashboard {
    pub fn update(&self, cache: &Cache) {
        let model = gio::ListStore::new::<glib::BoxedAnyObject>();

        // self.listbox.set_visible(false);
        // for child in self.listbox.children() {
        //     if let Some(row) = child.downcast_ref::<gtk::ListBoxRow>() {
        //         self.listbox.remove(row);
        //     }
        // }

        model.append(&glib::BoxedAnyObject::new(DashboardItem2::ActionNew));
        model.append(&glib::BoxedAnyObject::new(DashboardItem2::ActionOpen));

        // self.listbox.append(&action_row(
        //     "app.new",
        //     "New file",
        //     "document-new",
        //     Some(primary_accel!("n")),
        // ));
        // self.listbox.append(&action_row(
        //     "app.open",
        //     "Open...",
        //     "document-open",
        //     Some(primary_accel!("o")),
        // ));

        // let mut first_row = None;
        for filename in cache.recent_files() {
            // if let Some(row) = file_row(
            //     filename,
            //     glib::clone!(
            //         #[weak(rename_to = listbox)]
            //         self.listbox,
            //         #[strong]
            //         cache,
            //         move |row, filename| {
            //             cache.remove_file(filename);
            //             listbox.remove(row);
            //         }
            //     ),
            // ) {
            model.append(&glib::BoxedAnyObject::new(DashboardItem2::RecentFile(
                filename,
            )));

            //     self.listbox.append(&row);
            //     if first_row.is_none() {
            //         first_row = Some(row);
            //     }
            // }
        }
        // self.listbox.set_visible(true);
        // if let Some(row) = first_row {
        //     self.listbox.select_row(Some(&row));
        //     row.grab_focus();
        // }

        self.listbox.bind_model(Some(&model), create_widget_func);
    }

    pub fn get_widget(&self) -> gtk::Widget {
        self.container.clone().upcast()
    }
}
