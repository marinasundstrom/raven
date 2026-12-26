using System.Runtime.CompilerServices;

namespace Raven.ExtensionMethodsFixture;

public sealed class HandlerFixture(bool enabled)
{
    public int Reads { get; private set; }
    public int Next() => ++Reads;
    public HandlerFixture GetReceiver() { Reads++; return this; }
    public bool GetEnabled() { Reads++; return enabled; }
    public string ByRef(string message) => "string:" + message;
    public string ByRef([InterpolatedStringHandlerArgument("")] ref MessageHandler message) => message.Text + "/" + Reads;
    public string Write(string value) => "string:" + value;
    public string Write([InterpolatedStringHandlerArgument("")] MessageHandler message) => message.Text + "/" + Reads;

    public static string Choose(bool enabled, string message) => "string:" + message;
    public static string Choose(bool enabled, [InterpolatedStringHandlerArgument("enabled")] MessageHandler message) => message.Text;

    [InterpolatedStringHandler]
    public struct MessageHandler
    {
        public string Text;
        public MessageHandler(int length, int count, HandlerFixture target, out bool append)
            : this(length, count, target.enabledValue, out append) { }
        public MessageHandler(int length, int count, bool enabled, out bool append)
        {
            Text = $"{length}/{count}:";
            append = enabled;
        }
        public bool AppendLiteral(string text)
        {
            Text += text;
            return text != "stop";
        }
        public bool AppendFormatted<T>(T value, string? format = null)
        {
            Text += string.Format("{0:" + format + "}", value);
            return true;
        }
    }

    private bool enabledValue => enabled;
}

public static class HandlerExtensions
{
    public static string WriteExtension(this HandlerFixture target,
        [InterpolatedStringHandlerArgument("target")] HandlerFixture.MessageHandler message) => message.Text + "/" + target.Reads;
}
