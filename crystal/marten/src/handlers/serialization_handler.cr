class SerializationHandler < Marten::Handler
  SEED_FORMAT = /\A[a-z]{8}\z/

  def get
    query = request.query_params
    return head(400) unless query.size == 1

    seeds = query.fetch_all("seed")
    return head(400) unless seeds && seeds.size == 1
    seed = seeds[0]
    return head(400) unless SEED_FORMAT.matches?(seed)

    json(Array.new(100) { {seed: seed} })
  rescue URI::Error
    head(400)
  end
end
