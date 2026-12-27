class UserDetailHandler < Marten::Handler
  ID_FORMAT = /\A[0-9]{8}\z/

  def get
    # Route parameters are extracted from the raw (percent-encoded) path.
    id = URI.decode(params["id"].to_s)
    return head(400) unless ID_FORMAT.matches?(id)

    json({id: id})
  rescue URI::Error
    head(400)
  end
end
