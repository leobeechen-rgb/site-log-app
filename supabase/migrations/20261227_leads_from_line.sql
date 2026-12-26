-- 官方 LINE 一對一訊息 → 客戶詢問（已用 apply_migration「leads_from_line」套用；完整函式 hb_lead_from_line 見下）
alter table public.sitelog_leads add column if not exists line_user_id text unique,
  add column if not exists last_message text not null default '', add column if not exists last_message_at timestamptz;
alter table public.sitelog_leads drop constraint if exists sitelog_leads_status_check;
alter table public.sitelog_leads add constraint sitelog_leads_status_check check (status in ('待回覆','已約丈量','已報價','已簽約','沒成交','不是客戶'));

create or replace function public.hb_lead_from_line(p_event text, p_uid text, p_name text, p_text text)
returns text language plpgsql security definer set search_path to '' as $function$
declare v public.sitelog_leads; v_n int; v_name text; v_txt text; v_what text;
begin
  if p_uid !~ '^U[0-9a-f]{32}$' or length(coalesce(p_event,'')) not between 1 and 160 then raise exception 'invalid input'; end if;
  -- 自己、已綁定的業主、師傅：不是新客人
  if exists (select 1 from public.hb_staff_line_links where line_user_id = p_uid)
     or exists (select 1 from public.hb_owner_line_links where line_user_id = p_uid)
     or exists (select 1 from public.hb_line_contacts where line_user_id = p_uid and project_id is not null)
     or exists (select 1 from public.hb_crew where line_user_id = p_uid) then return 'known'; end if;
  insert into public.hb_line_oa_events(event_id) values ('lead:' || p_event) on conflict do nothing;
  get diagnostics v_n = row_count;
  if v_n = 0 then return 'dup'; end if;
  v_name := nullif(left(btrim(coalesce(p_name,'')), 60), '');
  v_txt := left(btrim(coalesce(p_text,'')), 500);
  insert into public.sitelog_leads(name, line_name, source, line_user_id, last_message, last_message_at)
  values (coalesce(v_name,'LINE 客人'), coalesce(v_name,''), 'LINE', p_uid, v_txt, now())
  on conflict (line_user_id) do nothing returning * into v;
  if v.id is not null then v_what := 'new';
  else
    select * into v from public.sitelog_leads where line_user_id = p_uid for update;
    v_what := case when v.status = '沒成交' then 'reopen' else 'update' end;
    update public.sitelog_leads set last_message = v_txt, last_message_at = now(), updated_at = now(),
      line_name = coalesce(v_name, line_name), status = case when status = '沒成交' then '待回覆' else status end
    where id = v.id;
  end if;
  if v_what in ('new','reopen') then
    begin
      perform public.hb_notify('system','lead', null, coalesce(v_name, v.name),
        case when v_what = 'new' then '官方 LINE 新客人' else '客人又傳訊息來了' end, left(v_txt, 90),
        jsonb_build_object('ld', v.id), 'linelead:' || p_event, null,
        case when v_what = 'new' then '官方 LINE 新客人' else '客人又傳訊息來了' end,
        coalesce(v_name, v.name) || '：' || left(v_txt, 90));
    exception when others then raise warning 'notify lead: %', sqlerrm;
    end;
  end if;
  return v_what;
end $function$;
revoke all on function public.hb_lead_from_line(text,text,text,text) from public, anon, authenticated;
grant execute on function public.hb_lead_from_line(text,text,text,text) to service_role;
