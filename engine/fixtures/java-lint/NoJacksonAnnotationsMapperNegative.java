import com.fasterxml.jackson.annotation.JsonInclude;

public class ProbeJSONMapper {
    @JsonInclude(JsonInclude.Include.NON_NULL)
    public String name;
}
