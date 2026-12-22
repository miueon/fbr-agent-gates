import java.util.List;

public class DtoNoInlineDefaultForOptionalObjectNegativeRequest {
    @NotNull
    public String requiredName = "name";

    public Boolean enabled = Boolean.FALSE;

    public List<String> tags = List.of();

    public int page = 1;

    public String optionalName;
}

@interface NotNull {
}
