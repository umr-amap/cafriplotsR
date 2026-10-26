-- Undo step 5: plot scope on the child tables.
-- DISABLE takes effect immediately; the DROPs are only so a re-run of
-- the migration starts clean.
-- written 2026-09-29 by dauby

ALTER TABLE public.data_liste_sub_plots DISABLE ROW LEVEL SECURITY;
DROP POLICY IF EXISTS plot_scope_select ON public.data_liste_sub_plots;
DROP POLICY IF EXISTS plot_scope_insert ON public.data_liste_sub_plots;
DROP POLICY IF EXISTS plot_scope_update ON public.data_liste_sub_plots;
DROP POLICY IF EXISTS plot_scope_delete ON public.data_liste_sub_plots;
ALTER TABLE public.data_subplot_feat DISABLE ROW LEVEL SECURITY;
DROP POLICY IF EXISTS plot_scope_select ON public.data_subplot_feat;
DROP POLICY IF EXISTS plot_scope_insert ON public.data_subplot_feat;
DROP POLICY IF EXISTS plot_scope_update ON public.data_subplot_feat;
DROP POLICY IF EXISTS plot_scope_delete ON public.data_subplot_feat;
ALTER TABLE public.data_individuals DISABLE ROW LEVEL SECURITY;
DROP POLICY IF EXISTS plot_scope_select ON public.data_individuals;
DROP POLICY IF EXISTS plot_scope_insert ON public.data_individuals;
DROP POLICY IF EXISTS plot_scope_update ON public.data_individuals;
DROP POLICY IF EXISTS plot_scope_delete ON public.data_individuals;
ALTER TABLE public.data_traits_measures DISABLE ROW LEVEL SECURITY;
DROP POLICY IF EXISTS plot_scope_select ON public.data_traits_measures;
DROP POLICY IF EXISTS plot_scope_insert ON public.data_traits_measures;
DROP POLICY IF EXISTS plot_scope_update ON public.data_traits_measures;
DROP POLICY IF EXISTS plot_scope_delete ON public.data_traits_measures;
ALTER TABLE public.data_ind_measures_feat DISABLE ROW LEVEL SECURITY;
DROP POLICY IF EXISTS plot_scope_select ON public.data_ind_measures_feat;
DROP POLICY IF EXISTS plot_scope_insert ON public.data_ind_measures_feat;
DROP POLICY IF EXISTS plot_scope_update ON public.data_ind_measures_feat;
DROP POLICY IF EXISTS plot_scope_delete ON public.data_ind_measures_feat;
ALTER TABLE public.data_link_specimens DISABLE ROW LEVEL SECURITY;
DROP POLICY IF EXISTS plot_scope_select ON public.data_link_specimens;
DROP POLICY IF EXISTS plot_scope_insert ON public.data_link_specimens;
DROP POLICY IF EXISTS plot_scope_update ON public.data_link_specimens;
DROP POLICY IF EXISTS plot_scope_delete ON public.data_link_specimens;
