// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type MessageId, type UserId}
import fluxer_gateway/core/packed_ids
import fluxer_gateway/core/permissions.{type Permissions}
import fluxer_gateway/core/snowflake
import fluxer_gateway/perms/native
import fluxer_gateway/perms/view
import gleam/bit_array
import gleam/dict.{type Dict}
import gleam/option.{type Option, None}
import gleam/result

pub type Need {
  View
  ViewMembers
  MessageAccess(message: MessageId)
  ChannelBits(required: Permissions)
}

pub opaque type Group {
  Group(native.Group)
}

pub opaque type Audience {
  Audience(native.Audience)
}

pub fn user(group: Group) -> Option(UserId) {
  let Group(found) = group
  case found {
    native.UserGroup(user) -> id.user_id(user) |> option.from_result
    native.RoleSetGroup(_) -> None
  }
}

pub fn is_exception(group: Group) -> Bool {
  let Group(found) = group
  case found {
    native.UserGroup(_) -> True
    native.RoleSetGroup(_) -> False
  }
}

pub fn contains(audience: Audience, group: Group) -> Bool {
  let Audience(found) = audience
  let Group(member) = group
  case member {
    native.RoleSetGroup(role_set) -> view.bit_at(found.role_sets, role_set)
    native.UserGroup(user) -> packed_ids.contains_sorted(found.users, user)
  }
}

pub opaque type Key {
  Key(role_sets: BitArray, users: packed_ids.PackedIds)
}

pub fn key(audience: Audience) -> Key {
  let Audience(found) = audience
  Key(role_sets: found.role_sets, users: found.users)
}

pub fn covers(audience: Audience, group: Group) -> Bool {
  let Audience(found) = audience
  let Group(member) = group
  case member {
    native.RoleSetGroup(role_set) ->
      role_set < bit_array.bit_size(found.role_sets)
    native.UserGroup(_) -> True
  }
}

pub fn extends(older: Audience, newer: Audience) -> Bool {
  let Audience(old) = older
  let Audience(new) = newer
  old.users == new.users
  && bit_array.slice(new.role_sets, 0, bit_array.byte_size(old.role_sets))
  == Ok(old.role_sets)
}

pub fn epoch(audience: Audience) -> Int {
  let Audience(found) = audience
  found.epoch
}

@internal
pub fn to_native_need(need: Need) -> native.Need {
  case need {
    View -> native.View
    ViewMembers -> native.ViewMembers
    MessageAccess(message) ->
      native.MessageAccess(snowflake.message_timestamp_ms(message))
    ChannelBits(required) -> native.ChannelBits(permissions.to_int(required))
  }
}

@internal
pub fn group_from_native(group: native.Group) -> Group {
  Group(group)
}

pub opaque type Renumber {
  Renumber(older: Dict(Int, Int))
}

@internal
pub fn renumber(table: BitArray) -> Renumber {
  Renumber(read_renumber(table, 0, dict.new()))
}

fn read_renumber(
  table: BitArray,
  new: Int,
  acc: Dict(Int, Int),
) -> Dict(Int, Int) {
  case table {
    <<old:32, rest:bits>> ->
      read_renumber(rest, new + 1, dict.insert(acc, old, new))
    _ -> acc
  }
}

pub fn moved(group: Group, by: Renumber) -> Result(Group, Nil) {
  case group {
    Group(native.RoleSetGroup(set)) ->
      dict.get(by.older, set)
      |> result.map(fn(new) { Group(native.RoleSetGroup(new)) })
    Group(native.UserGroup(_)) -> Ok(group)
  }
}

@internal
pub fn renumbered(group: Group, table: BitArray) -> Group {
  case group {
    Group(native.RoleSetGroup(set)) if set >= 0 ->
      case bit_array.slice(table, set * 4, 4) {
        Ok(<<old:32>>) -> Group(native.RoleSetGroup(old))
        _ -> group
      }
    _ -> group
  }
}

@internal
pub fn from_native(audience: native.Audience) -> Audience {
  Audience(audience)
}
