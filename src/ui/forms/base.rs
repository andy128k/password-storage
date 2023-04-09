use gtk::{glib, subclass::prelude::*};

pub type ValueChangeCallback<T> = Box<dyn Fn(Option<&T>)>;

pub trait FormWidget<T> {
    fn get_widget(&self) -> gtk::Widget;
    fn get_value(&self) -> Option<T>;
    fn set_value(&self, value: Option<&T>);
    fn connect_changed(&mut self, callback: ValueChangeCallback<T>);
}

mod imp {
    use super::*;
    use once_cell::sync::Lazy;

    #[derive(Default)]
    pub struct PSFormWidget;

    #[glib::object_interface]
    unsafe impl ObjectInterface for PSFormWidget {
        const NAME: &'static str = "PSFormWidget";
        type Prerequisites = (gtk::Widget,);

        fn properties() -> &'static [glib::ParamSpec] {
            static PROPERTIES: Lazy<Vec<glib::ParamSpec>> = Lazy::new(|| {
                vec![glib::ParamSpecObject::builder::<glib::Object>("form-value").build()]
            });
            &PROPERTIES
        }
    }
}

glib::wrapper! {
    pub struct PSFormWidget(ObjectInterface<imp::PSFormWidget>)
        @requires gtk::Widget;
}
