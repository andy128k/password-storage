use gtk::glib::{self, prelude::*, subclass::prelude::*};
use std::path::PathBuf;

mod imp {
    use super::*;

    #[derive(Default)]
    pub struct DashboardItem {}

    #[glib::object_subclass]
    impl ObjectSubclass for DashboardItem {
        const NAME: &'static str = "PSDashboardItem";
        type Type = super::DashboardItem;
    }

    impl ObjectImpl for DashboardItem {}
}

glib::wrapper! {
    pub struct DashboardItem(ObjectSubclass<imp::DashboardItem>);
}

pub enum DashboardItem2 {
    ActionNew,
    ActionOpen,
    RecentFile(PathBuf),
}
