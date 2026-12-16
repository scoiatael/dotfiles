{
  den.aspects.fly = {
    homeManager =
      { self', ... }:
      {
        home.packages = [ self'.packages.flyctl ];
      };
  };
}
