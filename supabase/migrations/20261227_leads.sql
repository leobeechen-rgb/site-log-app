-- 客戶詢問清單（簽約前）：資料卡、狀態、下次聯絡日。（已用 apply_migration「leads」套用）
create table if not exists public.sitelog_leads (
  id uuid primary key default gen_random_uuid(),
  name text not null default '', phone text not null default '', line_name text not null default '',
  source text not null default '', site text not null default '', budget text not null default '', note text not null default '',
  status text not null default '待回覆' check (status in ('待回覆','已約丈量','已報價','已簽約','沒成交')),
  next_date date,
  questionnaire_id uuid unique references public.sitelog_questionnaires(id) on delete set null,
  created_at timestamptz not null default now(), updated_at timestamptz not null default now()
);
alter table public.sitelog_leads enable row level security;
create policy hb_admin_all on public.sitelog_leads for all to authenticated
  using ((select public.is_hb_admin())) with check ((select public.is_hb_admin()));
