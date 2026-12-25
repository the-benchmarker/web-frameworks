defmodule Server.Benchmark do
  import Plug.Conn

  @id ~r/\A[0-9]{8}\z/
  @seed ~r/\A[a-z]{8}\z/
  @boundary ~r/\A[0-9A-Za-z'()+_,.\/:=? -]{1,70}\z/

  def user(conn, id) do
    if Regex.match?(@id, id), do: json(conn, %{id: id}), else: bad_request(conn)
  end

  def serialization(conn) do
    case Enum.to_list(URI.query_decoder(conn.query_string)) do
      [{"seed", seed}] ->
        if Regex.match?(@seed, seed) do
          json(conn, for(_ <- 1..100, do: %{seed: seed}))
        else
          bad_request(conn)
        end

      _ ->
        bad_request(conn)
    end
  rescue
    ArgumentError -> bad_request(conn)
  end

  def deserialization(conn) do
    cond do
      not json_media_type?(media_type(conn)) ->
        send_resp(conn, 415, "")

      conn.query_string != "" ->
        bad_request(conn)

      true ->
        case read_json_body(conn, []) do
          {:ok, body, conn} ->
            with {:ok, %{"items" => items}} <- Jason.decode(body),
                 {:ok, checksum} <- checksum(items) do
              json(conn, %{count: 100, checksum: checksum})
            else
              _ -> bad_request(conn)
            end

          {:error, conn} ->
            bad_request(conn)
        end
    end
  end

  def upload(conn) do
    if media_type(conn) != "multipart/form-data" do
      send_resp(conn, 415, "")
    else
      case get_req_header(conn, "content-type") do
        [content_type] ->
          case Plug.Conn.Utils.content_type(content_type) do
            {:ok, "multipart", "form-data", %{"boundary" => boundary}} ->
              if valid_boundary?(boundary), do: parse_upload(conn), else: bad_request(conn)

            _ ->
              bad_request(conn)
          end

        _ ->
          bad_request(conn)
      end
    end
  end

  # Preserve individual parts so the parser cannot collapse duplicate file fields.
  def multipart_to_params(parts, conn), do: {:ok, %{"parts" => parts}, conn}

  defp parse_upload(conn) do
    opts = Plug.Parsers.MULTIPART.init(multipart_to_params: {__MODULE__, :multipart_to_params, []})

    case Plug.Parsers.MULTIPART.parse(conn, "multipart", "form-data", %{}, opts) do
      {:ok, %{"parts" => parts}, parsed_conn} ->
        try do
          case Enum.filter(parts, fn {name, _, _} -> name == "file" end) do
            [{_, _, %Plug.Upload{} = file}] -> describe_file(parsed_conn, file)
            _ -> bad_request(parsed_conn)
          end
        after
          Enum.each(parts, fn
            {_, _, %Plug.Upload{} = file} -> Plug.Upload.delete(file)
            _ -> :ok
          end)
        end

      {:error, :too_large, parsed_conn} ->
        bad_request(parsed_conn)
    end
  rescue
    _error in [Plug.Parsers.ParseError, Plug.Parsers.BadEncodingError] -> bad_request(conn)
  end

  defp describe_file(conn, file) do
    case File.read(file.path) do
      {:ok, data} ->
        first_byte = if data == "", do: nil, else: :binary.first(data)
        last_byte = if data == "", do: nil, else: :binary.last(data)
        digest = :crypto.hash(:sha256, data) |> Base.encode16(case: :lower)
        json(conn, %{first_byte: first_byte, last_byte: last_byte, checksum: digest})

      {:error, _} ->
        send_resp(conn, 500, "")
    end
  end

  defp valid_boundary?(boundary) do
    Regex.match?(@boundary, boundary) and not String.ends_with?(boundary, " ")
  end

  defp media_type(conn) do
    case get_req_header(conn, "content-type") do
      [value] -> value |> String.split(";", parts: 2) |> hd() |> String.trim() |> String.downcase()
      _ -> ""
    end
  end

  defp json_media_type?(type) do
    type in ["application/json", "application/jsonrequest", "text/x-json"] or
      (String.contains?(type, "/") and String.ends_with?(type, "+json"))
  end

  defp read_json_body(conn, chunks) do
    case Plug.Conn.read_body(conn) do
      {:ok, data, conn} -> {:ok, IO.iodata_to_binary(Enum.reverse([data | chunks])), conn}
      {:more, data, conn} -> read_json_body(conn, [data | chunks])
      {:error, _} -> {:error, conn}
    end
  end

  defp checksum(items) when is_list(items) and length(items) == 100 do
    Enum.reduce_while(items, {:ok, 0}, fn
      %{"id" => id}, {:ok, sum} when is_number(id) and id >= 0 and id <= 1_000_000 ->
        if id == trunc(id), do: {:cont, {:ok, sum + trunc(id)}}, else: {:halt, :error}

      _, _ ->
        {:halt, :error}
    end)
  end

  defp checksum(_), do: :error

  defp json(conn, value) do
    conn |> put_resp_content_type("application/json") |> send_resp(200, Jason.encode!(value))
  end

  defp bad_request(conn), do: send_resp(conn, 400, "")
end
