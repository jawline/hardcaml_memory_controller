open Core
open Hardcaml
open Hardcaml_xilinx
open Signal

module Make (Config : sig
    val cell_width : int (* The size of each cell (used for strb and line segmentation) *)
    val line_width : int
    (* The width of the cache line in cells (e.g., if cell_width = 32 and line_size = 4 then the width of a cache line will be 128 bits). *)

    val num_cache_lines : int (* The depth the cache in cache lines *)
    val memory_address_width : int
    (* The width of the memory being addressed (used for metadata not for addressing cache lines). *)
  end) =
struct
  include Config

  module Address_utils = Axi4_address_utils.Make (struct
      let line_width = line_width
      let num_cache_lines = num_cache_lines
      let num_ways = 1
      let cell_width = cell_width
      let cell_address_width = memory_address_width
    end)

  (* We still need to byte address the strobe so we can tell which bytes to flush. *)
  let strb_width = cell_width * line_width / 8
  let cache_address_width = Address_utils.cache_addr_width
  let cell_to_cache_address = Address_utils.cell_to_cache_address
  let cache_address_to_byte_address = Address_utils.cache_address_to_byte_address

  module Read = struct
    type 'a t =
      { valid : 'a
      ; cache_address : 'a [@bits cache_address_width]
      }
    [@@deriving hardcaml]
  end

  module Write = struct
    type 'a t =
      { valid : 'a
      ; cell_valid : 'a
      ; cache_address : 'a [@bits cache_address_width]
      ; datas : 'a list [@bits cell_width] [@length line_width]
      ; address : 'a [@bits memory_address_width]
      ; meta_wstrb : 'a [@bits strb_width]
      ; real_wstrb : 'a
            [@bits strb_width]
            (* We split out the meta strb and real wstrb so we can avoid writing partial cells simply. *)
      ; dirty : 'a
      }
    [@@deriving hardcaml]
  end

  module Line_metadata = struct
    type 'a t =
      { valid : 'a
      ; address : 'a [@bits memory_address_width]
      ; strb : 'a [@bits strb_width]
      ; dirty : 'a
      ; cell_valid : 'a [@bits line_width]
      }
    [@@deriving hardcaml]
  end

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; read : 'a Read.t
      ; write : 'a Write.t
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { meta : 'a Line_metadata.t
      ; read_data : 'a list [@bits cell_width] [@length line_width]
      }
    [@@deriving hardcaml]
  end

  let read_latency = 1

  let mkram ~(clock : _ Clocking.t) =
    Simple_dual_port_ram.create
      ~simulation_name:"cache_line"
      ~byte_write_width:B8
      ~arch:(Blockram Read_before_write)
      ~address_collision_protection:Mux_output_ports
      ~address_collision_model:Lfsr
      ~size:num_cache_lines
      ~clock:clock.clock
      ~clear:clock.clear
  ;;

  let create ~build_mode _scope (i : _ I.t) =
    let reg_spec = Clocking.to_spec i.clock in
    let real_wstrb_per_cell = split_lsb ~part_width:(cell_width / 8) i.write.real_wstrb in
    let line_read_datas =
      List.map
        ~f:(fun (write_data, wstrb) ->
          mkram
            ~build_mode
            ~clock:i.clock
            ~write_enable:(repeat ~count:(cell_width / 8) i.write.valid &: wstrb)
            ~write_address:i.write.cache_address
            ~data:write_data
            ~read_enable:vdd
              (* TODO: Consider if we should gate this by read.enable, it
                 potentially makes timing worse but I think saves some power?
                 *)
            ~read_address:i.read.cache_address
            ~read_latency
            ())
        (List.zip_exn i.write.datas real_wstrb_per_cell)
    in
    (* TODO: Add a small buffer for write back to avoid tight paths from the BRAM back to the BRAM *)
    let cell_valid =
      split_lsb ~part_width:(cell_width / 8) i.write.meta_wstrb
      |> List.map ~f:(fun bytes_ -> reduce ~f:( &: ) (bits_lsb bytes_))
      |> concat_lsb
    in
    let line_metadata =
      let min_metadata_size =
        Line_metadata.sum_of_port_widths |> Int.round_up ~to_multiple_of:8
      in
      mkram
        ~build_mode
        ~clock:i.clock
        ~write_enable:(repeat ~count:(min_metadata_size / 8) i.write.valid)
        ~write_address:i.write.cache_address
        ~data:
          (Line_metadata.Of_signal.pack
             { valid = i.write.cell_valid
             ; address = i.write.address
             ; strb = i.write.meta_wstrb
             ; dirty = i.write.dirty
             ; cell_valid
             }
           |> uextend ~width:min_metadata_size)
        ~read_enable:vdd
        ~read_address:i.read.cache_address
        ~read_latency
        ()
      |> sel_bottom ~width:Line_metadata.sum_of_port_widths
      |> Line_metadata.Of_signal.unpack
    in
    { O.meta =
        { Line_metadata.valid =
            pipeline ~n:read_latency reg_spec i.read.valid &: line_metadata.valid
        ; address = line_metadata.address
        ; strb = line_metadata.strb
        ; dirty = line_metadata.dirty
        ; cell_valid = line_metadata.cell_valid
        }
    ; read_data = line_read_datas
    }
  ;;

  let hierarchical ~build_mode (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"cache_ram" (create ~build_mode) input
  ;;
end
