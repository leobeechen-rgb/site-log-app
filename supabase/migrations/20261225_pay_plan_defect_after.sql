-- 待收款總覽：各期預計收款日；缺失：工種、改善後照片（期限沿用既有 due_at）
alter table public.sitelog_defects add column if not exists trade text, add column if not exists after_photo_url text;
alter table public.sitelog_contracts add column if not exists pay_plan jsonb;
alter table public.sitelog_change_orders add column if not exists pay_plan jsonb;
notify pgrst, 'reload schema';
