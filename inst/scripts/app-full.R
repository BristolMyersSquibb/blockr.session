library(blockr.core)

options(g6R.layout_on_data_change = TRUE)

serve(
  blockr.dock::new_dock_board(extensions = blockr.dag::new_dag_extension()),
  plugins = custom_plugins(blockr.session::manage_project()),
  navbar = blockr.dock::custom_navbar(blockr.session::avatar_navbar_item()),
  loader = blockr.session::rack_loader()
)
