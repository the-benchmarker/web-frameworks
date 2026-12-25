defmodule Server do
  @id ~r/\A[0-9]{8}\z/
  @seed ~r/\A[a-z]{8}\z/
  @boundary ~r/\A[0-9A-Za-z'()+_,.\/:=? -]{1,70}\z/

  def init(req, state) do
    case dispatch(req) do
      {:json, value, req} ->
        req = :cowboy_req.reply(200, %{"content-type" => "application/json"}, Jason.encode!(value), req)
        {:ok, req, state}

      {status, req} ->
        {:ok, :cowboy_req.reply(status, %{}, "", req), state}
    end
  end

  defp dispatch(%{method: "GET", path: "/"} = req), do: {200, req}
  defp dispatch(%{method: "POST", path: "/user"} = req), do: {200, req}

  defp dispatch(%{method: "GET", path: "/user/" <> _} = req) do
    id = :cowboy_req.binding(:id, req)
    if is_binary(id) and Regex.match?(@id, id), do: {:json, %{id: id}, req}, else: {400, req}
  end

  defp dispatch(%{method: "GET", path: "/serialization"} = req) do
    case :cowboy_req.parse_qs(req) do
      [{"seed", seed}] when is_binary(seed) ->
        if Regex.match?(@seed, seed) do
          {:json, for(_ <- 1..100, do: %{seed: seed}), req}
        else
          {400, req}
        end

      _ ->
        {400, req}
    end
  catch
    :exit, _ -> {400, req}
  end

  defp dispatch(%{method: "POST", path: "/deserialization"} = req) do
    cond do
      not json_media_type?(media_type(req)) ->
        {415, req}

      :cowboy_req.qs(req) != "" ->
        {400, req}

      true ->
        {body, req} = read_body(req, [])

        with {:ok, %{"items" => items}} <- Jason.decode(body),
             {:ok, checksum} <- checksum(items) do
          {:json, %{count: 100, checksum: checksum}, req}
        else
          _ -> {400, req}
        end
    end
  end

  defp dispatch(%{method: "POST", path: "/upload"} = req) do
    cond do
      media_type(req) != "multipart/form-data" -> {415, req}
      not valid_boundary?(req) -> {400, req}
      true -> parse_upload(req)
    end
  end

  defp dispatch(req), do: {404, req}

  defp parse_upload(req) do
    case read_parts(req, 0, nil) do
      {1, result, req} when not is_nil(result) -> {:json, result, req}
      {_, _, req} -> {400, req}
    end
  rescue
    _ -> {400, req}
  catch
    :exit, _ -> {400, req}
  end

  defp read_parts(req, file_fields, result) do
    case :cowboy_req.read_part(req) do
      {:done, req} ->
        {file_fields, result, req}

      {:ok, headers, req} ->
        case :cow_multipart.form_data(headers) do
          {:file, "file", "", _} ->
            {req, _} = read_part(req, nil)
            read_parts(req, file_fields, result)

          {:file, "file", _filename, _} ->
            initial = %{first_byte: nil, last_byte: nil, hash: :crypto.hash_init(:sha256)}
            {req, file} = read_part(req, initial)
            digest = file.hash |> :crypto.hash_final() |> Base.encode16(case: :lower)
            result = %{first_byte: file.first_byte, last_byte: file.last_byte, checksum: digest}
            read_parts(req, file_fields + 1, result)

          {:data, "file"} ->
            {req, _} = read_part(req, nil)
            read_parts(req, file_fields + 1, result)

          _ ->
            {req, _} = read_part(req, nil)
            read_parts(req, file_fields, result)
        end
    end
  end

  defp read_part(req, file) do
    case :cowboy_req.read_part_body(req, %{length: 64_000}) do
      {:more, bytes, req} -> read_part(req, record_bytes(file, bytes))
      {:ok, bytes, req} -> {req, record_bytes(file, bytes)}
    end
  end

  defp record_bytes(nil, _bytes), do: nil
  defp record_bytes(file, ""), do: file

  defp record_bytes(file, bytes) do
    %{
      file
      | first_byte: file.first_byte || :binary.first(bytes),
        last_byte: :binary.last(bytes),
        hash: :crypto.hash_update(file.hash, bytes)
    }
  end

  defp valid_boundary?(req) do
    case :cowboy_req.parse_header("content-type", req) do
      {"multipart", "form-data", params} ->
        case List.keyfind(params, "boundary", 0) do
          {_, boundary} -> Regex.match?(@boundary, boundary) and not String.ends_with?(boundary, " ")
          nil -> false
        end

      _ ->
        false
    end
  catch
    :exit, _ -> false
  end

  defp media_type(req) do
    case :cowboy_req.header("content-type", req) do
      :undefined -> ""
      value -> value |> String.split(";", parts: 2) |> hd() |> String.trim() |> String.downcase()
    end
  end

  defp json_media_type?(type) do
    type in ["application/json", "application/jsonrequest", "text/x-json"] or
      (String.contains?(type, "/") and String.ends_with?(type, "+json"))
  end

  defp read_body(req, chunks) do
    case :cowboy_req.read_body(req) do
      {:ok, body, req} -> {IO.iodata_to_binary(Enum.reverse([body | chunks])), req}
      {:more, body, req} -> read_body(req, [body | chunks])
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

  def routes do
    [
      {"/", __MODULE__, []},
      {"/user", __MODULE__, []},
      {"/user/:id", __MODULE__, []},
      {"/serialization", __MODULE__, []},
      {"/deserialization", __MODULE__, []},
      {"/upload", __MODULE__, []}
    ]
  end
end
